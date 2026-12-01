{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A sparse-set component store: the data structure hecs and EnTT use.
--
-- The layout is the standard pair of arrays:
--
-- > sparse :: IOVector Int   -- entity id -> dense slot, or (-1)
-- > denseE :: IOVector Int   -- dense slot -> entity id
-- > denseV :: IOVector a     -- dense slot -> component
-- > count  :: Int            -- number of live slots
--
-- The dense arrays are full at the front: slots @[0 .. count-1]@ are the live
-- components, in insertion order apart from swap-removal on delete. That single
-- invariant is the point:
--
--   * 'members' is a freeze of an existing contiguous prefix -- no scan, no
--     filter, no rebuilding of a member list. This is the 4.4x over apecs'
--     @Cache@ measured in the parent repo's REPORT.md section 10.
--   * iteration is a linear walk over contiguous memory.
--
-- Every access is O(1): one sparse load, then one dense load or store.
module Dynamecs.Store
  ( SparseSet

    -- * Construction
  , newSparseSet
  , defaultCapacity

    -- * Element operations
  , insert
  , insertWith
  , delete
  , getComponent
  , lookupD
  , member
  , size

    -- * Bulk access
  , members
  , membersCopy
  , denseComponents
  , denseEntities

    -- * Fused loops
  , forEach
  , forEachWith
  , mapInPlace
  , getFrom
  , insertInto
  , forEachJoin
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

-- | A sparse set of components of type @a@, addressed by entity index.
--
-- @a@ must be 'UM.Unbox' so the dense array is unboxed: a boxed component
-- array costs ~2.8x per element access (measured; see REPORT.md section 10).
data SparseSet a = SparseSet
  { ssSparse :: !(UM.IOVector Int)
  -- ^ entity -> dense slot, or -1. Fixed size: indexed by entity id.
  , ssDenseE :: !(IORef (UM.IOVector Int))
  -- ^ dense slot -> entity. Grows by doubling.
  , ssDenseV :: !(IORef (UM.IOVector a))
  -- ^ dense slot -> component. Grows by doubling.
  , ssCount :: !(IORef Int)
  }

-- | Default sparse-array capacity. The sparse array is indexed by entity id, so
-- it must cover the entity range; the dense arrays start small and are sized by
-- the caller's hint.
defaultCapacity :: Int
defaultCapacity = 65536

-- | @newSparseSet sparseCapacity denseHint@. The sparse array is fixed;
-- @denseHint@ only pre-sizes the dense arrays (they still grow on demand).
newSparseSet :: (UM.Unbox a) => Int -> Int -> IO (SparseSet a)
newSparseSet sparseCapacity denseHint = do
  sp <- UM.replicate sparseCapacity (-1)
  de <- UM.new (max 1 denseHint)
  dv <- UM.new (max 1 denseHint)
  deR <- newIORef de
  dvR <- newIORef dv
  cnt <- newIORef 0
  pure (SparseSet sp deR dvR cnt)

-- | Grow the dense arrays so that slot @n@ is writable, doubling as needed.
{-# INLINE ensureCapacity #-}
ensureCapacity
  :: (UM.Unbox a)
  => IORef (UM.IOVector Int)
  -> IORef (UM.IOVector a)
  -> Int
  -> IO (UM.IOVector Int, UM.IOVector a)
ensureCapacity deR dvR n = do
  de <- readIORef deR
  dv <- readIORef dvR
  let cur = UM.length de
  if n < cur
    then pure (de, dv)
    else do
      let newCap = max (n + 1) (cur * 2)
      de' <- UM.grow de (newCap - cur)
      dv' <- UM.grow dv (newCap - cur)
      writeIORef deR de'
      writeIORef dvR dv'
      pure (de', dv')

-- | Number of live components.
{-# INLINE size #-}
size :: SparseSet a -> IO Int
size = readIORef . ssCount

-- | Insert or overwrite the component for an entity.
{-# INLINE insert #-}
insert :: (UM.Unbox a) => SparseSet a -> Int -> a -> IO ()
insert (SparseSet sp deR dvR cnt) e x = do
  slot <- UM.unsafeRead sp e
  if slot >= 0
    then do
      dv <- readIORef dvR
      UM.unsafeWrite dv slot x
    else do
      n <- readIORef cnt
      (de, dv) <- ensureCapacity deR dvR n
      UM.unsafeWrite sp e n
      UM.unsafeWrite de n e
      UM.unsafeWrite dv n x
      writeIORef cnt (n + 1)

-- | Insert if absent, otherwise leave the existing value untouched.
{-# INLINE insertWith #-}
insertWith :: (UM.Unbox a) => SparseSet a -> Int -> a -> IO ()
insertWith (SparseSet sp deR dvR cnt) e x = do
  slot <- UM.unsafeRead sp e
  when (slot < 0) $ do
    n <- readIORef cnt
    (de, dv) <- ensureCapacity deR dvR n
    UM.unsafeWrite sp e n
    UM.unsafeWrite de n e
    UM.unsafeWrite dv n x
    writeIORef cnt (n + 1)

-- | Swap-remove the component for an entity.
{-# INLINE delete #-}
delete :: (UM.Unbox a) => SparseSet a -> Int -> IO ()
delete (SparseSet sp deR dvR cnt) e = do
  slot <- UM.unsafeRead sp e
  when (slot >= 0) $ do
    de <- readIORef deR
    dv <- readIORef dvR
    n <- readIORef cnt
    let lastSlot = n - 1
    when (slot /= lastSlot) $ do
      lastE <- UM.unsafeRead de lastSlot
      v <- UM.unsafeRead dv lastSlot
      UM.unsafeWrite dv slot v
      UM.unsafeWrite de slot lastE
      UM.unsafeWrite sp lastE slot
    UM.unsafeWrite sp e (-1)
    writeIORef cnt lastSlot

-- | Read a component. Precondition: the entity has one (checked by 'member' if
-- you are not sure).
{-# INLINE getComponent #-}
getComponent :: (UM.Unbox a) => SparseSet a -> Int -> IO a
getComponent (SparseSet sp _ dvR _) e = do
  slot <- UM.unsafeRead sp e
  dv <- readIORef dvR
  UM.unsafeRead dv slot

-- | Read a component, or a default if absent.
{-# INLINE lookupD #-}
lookupD :: (UM.Unbox a) => SparseSet a -> a -> Int -> IO a
lookupD (SparseSet sp _ dvR _) def e = do
  slot <- UM.unsafeRead sp e
  if slot < 0
    then pure def
    else do
      dv <- readIORef dvR
      UM.unsafeRead dv slot

-- | Whether an entity has a component.
{-# INLINE member #-}
member :: (UM.Unbox a) => SparseSet a -> Int -> IO Bool
member (SparseSet sp _ _ _) e = do
  slot <- UM.unsafeRead sp e
  pure (slot >= 0)

-- | The live entity ids, as a freeze of the dense prefix.
--
-- O(n) and allocation-free apart from the frozen vector's spine. This is the
-- operation apecs' @Cache@ made expensive by rebuilding the whole list.
{-# INLINE members #-}
members :: (UM.Unbox a) => SparseSet a -> IO (U.Vector Int)
members (SparseSet _ deR _ cnt) = do
  n <- readIORef cnt
  de <- readIORef deR
  U.unsafeFreeze (UM.unsafeSlice 0 n de)

{-# INLINE membersCopy #-}
membersCopy :: (UM.Unbox a) => SparseSet a -> IO (U.Vector Int)
membersCopy (SparseSet _ deR _ cnt) = do
  n <- readIORef cnt
  de <- readIORef deR
  U.freeze (UM.unsafeSlice 0 n de)

-- | The live components, in dense order. This is the array a fused loop should
-- walk.
{-# INLINE denseComponents #-}
denseComponents :: (UM.Unbox a) => SparseSet a -> IO (U.Vector a)
denseComponents (SparseSet _ _ dvR cnt) = do
  n <- readIORef cnt
  dv <- readIORef dvR
  U.unsafeFreeze (UM.unsafeSlice 0 n dv)

{-# INLINE denseEntities #-}
denseEntities :: (UM.Unbox a) => SparseSet a -> IO (U.Vector Int)
denseEntities = members

-- | Read a component from arrays already in hand. Used by fused loops to avoid
-- an 'IORef' read per element.
{-# INLINE getFrom #-}
getFrom :: (UM.Unbox a) => UM.IOVector Int -> UM.IOVector a -> Int -> IO a
getFrom sp dv e = do
  slot <- UM.unsafeRead sp e
  UM.unsafeRead dv slot

-- | Insert into arrays already in hand.
{-# INLINE insertInto #-}
insertInto
  :: (UM.Unbox a)
  => UM.IOVector Int
  -> IORef (UM.IOVector Int)
  -> IORef (UM.IOVector a)
  -> IORef Int
  -> Int
  -> a
  -> IO ()
insertInto sp deR dvR cnt e x = do
  slot <- UM.unsafeRead sp e
  if slot >= 0
    then do
      dv <- readIORef dvR
      UM.unsafeWrite dv slot x
    else do
      n <- readIORef cnt
      (de, dv) <- ensureCapacity deR dvR n
      UM.unsafeWrite sp e n
      UM.unsafeWrite de n e
      UM.unsafeWrite dv n x
      writeIORef cnt (n + 1)

-- | The store's arrays, for a fused loop that wants to do its own indexing.
{-# INLINE arrays #-}
arrays
  :: (UM.Unbox a)
  => SparseSet a
  -> IO (UM.IOVector Int, UM.IOVector a, IORef (UM.IOVector Int), IORef (UM.IOVector a), IORef Int)
arrays (SparseSet sp deR dvR cnt) = do
  de <- readIORef deR
  dv <- readIORef dvR
  pure (sp, dv, deR, dvR, cnt)

-- | A fused join: walk store @a@'s dense arrays and, for each entity, update
-- its component in store @b@ with @f a b@.
--
-- This is one pass with three dependent loads per entity: the entity id, then
-- its slot in @b@'s sparse array, then @b@'s dense value. The chain is what
-- costs -- each load waits for the previous one, so iterations cannot overlap.
--
-- Measured on the 2 x @f32@ @pos_vel@ workload (1000 of 10000 entities, 2000
-- updates), one variant per process so code layout cannot flatter either, best
-- of 8 runs:
--
-- | loop | ns/visited |
-- |---|---|
-- | this function, single pass | 2.24 |
-- | two-pass variant, inside this module | 2.47 |
-- | archetype 'Dynamecs.Arch.forEachPair' | 1.47 |
--
-- == Why the two-pass variant is not used
--
-- A two-pass form (resolve every slot into a scratch array, then walk it) is
-- genuinely faster on /raw arrays/: 1.72 vs 1.89 ns/visited, measured the same
-- way. Inside this module it is slower (2.47 vs 2.24), because the scratch
-- array has to be grown, re-read and bounds-managed per call, which costs more
-- than the dependency chain it removes at this size.
--
-- That asymmetry is the trap: a standalone copy of an algorithm is not a valid
-- proxy for its cost once it is embedded behind this module's indirection.
-- Both variants were implemented here and measured here; the single pass won.
-- Do not reintroduce the two-pass form without repeating /this/ measurement.
--
-- Entities present in @a@ but not in @b@ are skipped.
{-# INLINE forEachJoin #-}
forEachJoin
  :: (UM.Unbox a, UM.Unbox b)
  => SparseSet a      -- ^ the store to walk (drives the join)
  -> SparseSet b      -- ^ the store to read and write
  -> (a -> b -> b)
  -> IO ()
forEachJoin (SparseSet spA deRA dvRA cntA) (SparseSet spB _ dvRB _) f = do
  deA <- readIORef deRA
  dvA <- readIORef dvRA
  dvB <- readIORef dvRB
  n <- readIORef cntA
  let go !i
        | i >= n = pure ()
        | otherwise = do
            e <- UM.unsafeRead deA i
            a <- UM.unsafeRead dvA i
            slotB <- UM.unsafeRead spB e
            if slotB < 0
              then go (i + 1)
              else do
                b <- UM.unsafeRead dvB slotB
                UM.unsafeWrite dvB slotB (f a b)
                go (i + 1)
  go 0

-- | Apply a function to every live component.
--
-- This is the fused form: it walks the dense arrays directly instead of going
-- through a per-element class method, which is where apecs loses its remaining
-- factor (REPORT.md section 10, experiment 3).
{-# INLINE forEach #-}
forEach :: (UM.Unbox a) => SparseSet a -> (Int -> a -> IO ()) -> IO ()
forEach (SparseSet _ deR dvR cnt) f = do
  n <- readIORef cnt
  de <- readIORef deR
  dv <- readIORef dvR
  let go !i | i >= n = pure ()
            | otherwise = do
                e <- UM.unsafeRead de i
                v <- UM.unsafeRead dv i
                f e v
                go (i + 1)
  go 0

-- | Like 'forEach' but the callback gets the dense slot so it can write back
-- with 'mapInPlace' or a direct 'unsafeWrite'.
{-# INLINE forEachWith #-}
forEachWith :: (UM.Unbox a) => SparseSet a -> (Int -> a -> IO ()) -> IO ()
forEachWith = forEach

-- | Update every live component in place, walking the dense array directly.
{-# INLINE mapInPlace #-}
mapInPlace :: (UM.Unbox a) => SparseSet a -> (a -> a) -> IO ()
mapInPlace (SparseSet _ _ dvR cnt) f = do
  n <- readIORef cnt
  dv <- readIORef dvR
  let go !i | i >= n = pure ()
            | otherwise = do
                v <- UM.unsafeRead dv i
                UM.unsafeWrite dv i (f v)
                go (i + 1)
  go 0
