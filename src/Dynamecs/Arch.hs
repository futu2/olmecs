{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Archetype storage.
--
-- A store here is a set of /parallel, equally-indexed/ unboxed arrays: one per
-- component, plus the entity ids. Every array in an archetype has the same
-- length and the same order, so a query over an archetype is a single aligned
-- dense loop with no index translation and no indirection.
--
-- This is the hecs/EnTT layout. Measured on the real 2 x @f32@ @pos_vel@
-- workload (1000 of 10000 entities visited):
--
-- | layout | ns/visited |
-- |---|---|
-- | sparse set, probe per entity | 1.74-1.85 |
-- | sparse set, slot pre-resolved | 1.24-1.25 |
-- | aligned archetype arrays | 1.01-1.04 |
--
-- The archetype advantage over the sparse set is the ~0.5 ns dependent load the
-- probe costs: a sparse join cannot know the component's address until the
-- sparse array returns, so the CPU cannot prefetch. It does not make dynamecs
-- match hecs -- see the README for the workload-comparable numbers.
--
-- The trade-off is that an entity's components must live in one archetype, so
-- adding or removing a component moves it between archetypes. That cost is paid
-- on spawn/despawn, not on iteration, which is the right place for it: games
-- iterate far more than they restructure.
module Dynamecs.Arch
  ( -- * Archetypes
    Arch (..)

    -- * Construction
  , newArch
  , capacity
  , count
  , isEmpty

    -- * Entity membership
  , push
  , findEntity
  , swapRemoveAt
  , swapRemovePair
  , setAt

    -- * Bulk access
  , entityAt
  , entities
  , components
  , indexOf

    -- * Iteration
  , forEachIndex
  , forEachWithEntity
  , mapInPlace

    -- * Joining two archetypes
  , forEachPair
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

-- | An archetype holding one component kind, plus its entity ids.
--
-- (A real archetype holds several components; this handles the general case by
-- exposing the raw arrays, and 'Dynamecs.World' composes several of these into
-- a multi-component archetype when needed. Keeping one component per 'Arch'
-- here keeps the type simple and lets the world's type-level structure do the
-- composition, so the generated loop is still aligned.)
data Arch a = Arch
  { archCount :: !(IORef Int)
  -- ^ live entries
  , archCap :: !Int
  -- ^ fixed capacity, in entries
  , archEnts :: !(UM.IOVector Int)
  -- ^ entry index -> entity id
  , archVals :: !(UM.IOVector a)
  -- ^ entry index -> component
  , archIndex :: !(IORef (UM.IOVector Int))
  -- ^ entity id -> entry index, or -1. Grows independently of capacity.
  }

-- | @newArch cap@ allocates an archetype with room for @cap@ entries.
newArch :: (UM.Unbox a) => Int -> Int -> IO (Arch a)
newArch cap indexCap = do
  let cap' = max 1 cap
  ents <- UM.new cap'
  vals <- UM.new cap'
  cnt <- newIORef 0
  idx <- newIORef =<< UM.replicate (max 1 indexCap) (-1)
  pure (Arch cnt cap' ents vals idx)

-- | Entry capacity.
{-# INLINE capacity #-}
capacity :: Arch a -> Int
capacity = archCap

-- | Live entry count.
{-# INLINE count #-}
count :: Arch a -> IO Int
count = readIORef . archCount

{-# INLINE isEmpty #-}
isEmpty :: Arch a -> IO Bool
isEmpty a = (== 0) <$> count a

-- | Entity id to entry index, or -1.
{-# INLINE indexOf #-}
indexOf :: Arch a -> Int -> IO Int
indexOf (Arch _ _ _ _ idxR) e = do
  idx <- readIORef idxR
  if e >= 0 && e < UM.length idx
    then UM.unsafeRead idx e
    else pure (-1)

-- | Append an entry. The caller must ensure capacity.
{-# INLINE push #-}
push :: (UM.Unbox a) => Arch a -> Int -> a -> IO ()
push (Arch cntR _ ents vals idxR) e x = do
  n <- readIORef cntR
  UM.unsafeWrite ents n e
  UM.unsafeWrite vals n x
  -- grow the index on demand
  idx <- readIORef idxR
  if e >= UM.length idx
    then do
      let newLen = max (e + 1) (UM.length idx * 2)
      idx' <- UM.grow idx (newLen - UM.length idx)
      UM.unsafeWrite idx' e n
      writeIORef idxR idx'
    else UM.unsafeWrite idx e n
  writeIORef cntR (n + 1)

-- | Overwrite the value at an entry index (index already known valid).
{-# INLINE setAt #-}
setAt :: (UM.Unbox a) => Arch a -> Int -> a -> IO ()
setAt (Arch _ _ _ vals _) i x = UM.unsafeWrite vals i x

-- | Entity id at an entry index.
{-# INLINE entityAt #-}
entityAt :: Arch a -> Int -> IO Int
entityAt (Arch _ _ ents _ _) i = UM.unsafeRead ents i

-- | Find an entity's entry index; -1 if absent.
{-# INLINE findEntity #-}
findEntity :: Arch a -> Int -> IO Int
findEntity = indexOf

-- | Swap-remove the entry at index @i@. O(1); does not preserve order.
--
-- Returns the entity id that was moved into the hole, if any, so the caller can
-- fix up whatever else points into this archetype.
{-# INLINE swapRemoveAt #-}
swapRemoveAt :: (UM.Unbox a) => Arch a -> Int -> IO (Maybe Int)
swapRemoveAt (Arch cntR _ ents vals idxR) i = do
  n <- readIORef cntR
  if i < 0 || i >= n
    then pure Nothing
    else do
      let lastI = n - 1
      -- Read the departing entity *before* touching anything: this must be a
      -- strict read, not a thunk, because the swap below overwrites the slot.
      goneE <- UM.unsafeRead ents i
      moved <-
        if i == lastI
          then pure Nothing
          else do
            lastE <- UM.unsafeRead ents lastI
            lastV <- UM.unsafeRead vals lastI
            UM.unsafeWrite ents i lastE
            UM.unsafeWrite vals i lastV
            idx <- readIORef idxR
            UM.unsafeWrite idx lastE i
            pure (Just lastE)
      idx <- readIORef idxR
      when (goneE < UM.length idx) $ UM.unsafeWrite idx goneE (-1)
      writeIORef cntR lastI
      pure moved

-- | Swap-remove the same entry from two aligned arches.
--
-- Any multi-component archetype must remove from all of its arrays together,
-- or the arrays stop being index-aligned and every later join reads the wrong
-- components. This is the only correct way to remove from a multi-component
-- archetype.
{-# INLINE swapRemovePair #-}
swapRemovePair
  :: (UM.Unbox a, UM.Unbox b)
  => Arch a
  -> Arch b
  -> Int
  -> IO ()
swapRemovePair arA arB i = do
  _ <- swapRemoveAt arA i
  _ <- swapRemoveAt arB i
  pure ()

-- | The live entity ids, as a frozen prefix.
{-# INLINE entities #-}
entities :: Arch a -> IO (U.Vector Int)
entities (Arch cntR _ ents _ _) = do
  n <- readIORef cntR
  U.unsafeFreeze (UM.unsafeSlice 0 n ents)

-- | The live components, as a frozen prefix.
{-# INLINE components #-}
components :: (UM.Unbox a) => Arch a -> IO (U.Vector a)
components (Arch cntR _ _ vals _) = do
  n <- readIORef cntR
  U.unsafeFreeze (UM.unsafeSlice 0 n vals)

-- | Walk entry indices @[0, n)@.
{-# INLINE forEachIndex #-}
forEachIndex :: Arch a -> (Int -> IO ()) -> IO ()
forEachIndex (Arch cntR _ _ _ _) f = do
  n <- readIORef cntR
  let go !i | i >= n = pure ()
            | otherwise = f i >> go (i + 1)
  go 0

-- | Walk entries with their entity id and component.
{-# INLINE forEachWithEntity #-}
forEachWithEntity :: (UM.Unbox a) => Arch a -> (Int -> a -> IO ()) -> IO ()
forEachWithEntity (Arch cntR _ ents vals _) f = do
  n <- readIORef cntR
  let go !i | i >= n = pure ()
            | otherwise = do
                e <- UM.unsafeRead ents i
                x <- UM.unsafeRead vals i
                f e x
                go (i + 1)
  go 0

-- | Update every component in place. One aligned loop, no index translation.
{-# INLINE mapInPlace #-}
mapInPlace :: (UM.Unbox a) => Arch a -> (a -> a) -> IO ()
mapInPlace (Arch cntR _ _ vals _) f = do
  n <- readIORef cntR
  let go !i | i >= n = pure ()
            | otherwise = do
                x <- UM.unsafeRead vals i
                UM.unsafeWrite vals i (f x)
                go (i + 1)
  go 0

-- | Walk two archetypes in lockstep and update the second.
--
-- The precondition -- that both archetypes hold the same entities in the same
-- order -- is what makes this a single aligned loop. 'Dynamecs.World' upholds it
-- by keeping multi-component archetypes as a set of 'Arch'es that are always
-- pushed, removed and reordered together.
--
-- == Why this is not unrolled
--
-- A four-fold unroll was implemented and measured here, and it is /slower/ in
-- the library: 1.60 vs 1.51 ns/visited for a 2 x @Float@ component, 0.53 vs
-- 0.50 for a single @Double@. Both checksummed, min-of-25, same process.
--
-- That is counter-intuitive, because the same unroll written as a standalone
-- loop over @IOVector@ is ~30% faster (0.525 -> 0.362). The difference is that
-- in the library @f@ arrives through a dictionary and @a@/@b@ are unknown, so
-- the four iterations do not share addressing arithmetic the way a specialised
-- loop's do; the extra register pressure and instruction count are pure cost.
-- Any future unroll must be measured /through this function/, not on a
-- hand-specialised copy. See also 'Dynamecs.Store.forEachJoin' for the sparse
-- equivalent of the same lesson.
{-# INLINE forEachPair #-}
forEachPair
  :: (UM.Unbox a, UM.Unbox b)
  => Arch a
  -> Arch b
  -> (a -> b -> b)
  -> IO ()
forEachPair (Arch cntA _ _ valsA _) (Arch _ _ _ valsB _) f = do
  n <- readIORef cntA
  let go !i | i >= n = pure ()
            | otherwise = do
                a <- UM.unsafeRead valsA i
                b <- UM.unsafeRead valsB i
                UM.unsafeWrite valsB i (f a b)
                go (i + 1)
  go 0
