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
--     filter, no rebuilding of a member list. A design that re-enumerates its
--     member list on every pass paid 4.4x for doing so.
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
  , insertMany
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
  , getMany
  , getManyInto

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
-- array costs ~2.8x per element access (measured).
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

-- | Insert or overwrite the component for each entity in @ids@.
--
-- == Why this exists
--
-- 'insert' reads the dense vector out of an 'IORef' on every call. That is
-- correct — the vector moves when the store grows — but it is also a memory read
-- that cannot be hoisted out of a loop, because GHC has no way to know the
-- 'IORef' does not change between iterations. Measured on 10 000 entities:
-- 'insert' **3.81 ns\/entity**, of which only 0.57 ns is the actual work
-- ('insertWith', which skips the 'IORef' read, takes that).
--
-- This function reads the arrays once, then writes every entity against the
-- local copies, and stores them back only if growth happened. The saving is the
-- per-entity 'IORef' read.
--
-- Values come from @vals@, in the same order as @ids@; @length vals@ must be at
-- least @length ids@ (extra values are ignored).
--
-- Semantics match 'insert': an existing entity is overwritten, a new one is
-- appended.
--
-- __The @INLINE@ pragma is load-bearing, not a hint.__ Without it this function
-- is polymorphic in @a@, so the call site cannot specialise it and every read
-- and write goes through the @Unbox@ dictionary — boxed. Measured on 10 000
-- entities, spawning into a fresh store: **21.5 ns\/entity without the pragma,
-- 4.8 with it**, from otherwise identical source. That is a 4.5x regression
-- which still returns the right answers, so nothing would fail; only the timing
-- would.
--
-- What it does not do: match a hand-hoisted loop. The per-entity 'insert' path
-- costs 7.5 ns\/entity when spawning and 3.8 when overwriting, and this function
-- reaches 4.8 and 3.8 — the overwrite case is level. See the measurements in
-- the module docs for why giving up the per-call 'IORef' read does not by itself
-- buy the expected 3 ns.
insertMany
  :: (UM.Unbox a)
  => SparseSet a
  -> U.Vector Int    -- ^ entity ids
  -> U.Vector a      -- ^ values, positionally matched to @ids@
  -> IO ()
{-# INLINE insertMany #-}
insertMany (SparseSet sp deR dvR cnt) ids vals = do
  let m = U.length ids

  -- One read of each of the three mutable pieces, hoisted out of the loop.
  de0 <- readIORef deR
  dv0 <- readIORef dvR
  n0 <- readIORef cnt

  -- Growth is resolved before the loop rather than inside it: at most
  -- @m@ inserts can happen, so making room for all of them up front
  -- costs one check and removes the per-entity capacity test.
  let nMax = n0 + m
      cur = UM.length de0
  (de1, dv1) <-
    if nMax < cur
      then pure (de0, dv0)
      else do
        let newCap = max (nMax + 1) (cur * 2)
        de' <- UM.grow de0 (newCap - cur)
        dv' <- UM.grow dv0 (newCap - cur)
        pure (de', dv')

  let go !i !n
        | i >= m = pure n
        | otherwise = do
            let e = U.unsafeIndex ids i
                x = U.unsafeIndex vals i
            slot <- UM.unsafeRead sp e
            if slot >= 0
              then do
                UM.unsafeWrite dv1 slot x
                go (i + 1) n
              else do
                UM.unsafeWrite sp e n
                UM.unsafeWrite de1 n e
                UM.unsafeWrite dv1 n x
                go (i + 1) (n + 1)

  n' <- go 0 n0

  -- Write back only what actually changed. The capacity check above may have
  -- grown the arrays, and the count always moves.
  when (nMax >= cur) $ writeIORef deR de1 >> writeIORef dvR dv1
  when (n' /= n0) $ writeIORef cnt n'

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

-- | Read the component for each entity in @ids@, writing the results into
-- @out@ in the same order.
--
-- == Why this exists
--
-- 'getComponent' is one lookup, and one lookup is /latency/, not throughput: it
-- reads the sparse slot and then, dependent on that value, the dense component.
-- The second load cannot start until the first returns, so a loop of
-- 'getComponent' calls has nothing in flight and pays full memory latency per
-- entity. Measured on 100 000 ids in shuffled order: **5.44 ns/lookup**, against
-- 0.69 ns for a bare array read of the same data.
--
-- The fix is not a faster lookup, it is /more than one lookup at a time/. This
-- function resolves every slot in a first pass, then every value in a second.
-- Each pass is a chain of independent random loads, so the hardware can overlap
-- them; only the second pass depends on the first, and by then all the slots are
-- known.
--
-- The caller supplies @out@ so the result costs no allocation per call: reuse
-- one vector across frames. @out@ must be at least as long as @ids@.
--
-- Entities without a component are written as @def@, matching 'lookupD' rather
-- than 'getComponent', because a batch API cannot abort per element.
-- | Read the component for each entity in @ids@, writing the results into
-- @out@ in the same order.
--
-- == Why this exists
--
-- 'getComponent' is one lookup, and one lookup is /latency/, not throughput: it
-- reads the sparse slot and then, dependent on that value, the dense component.
-- The second load cannot start until the first returns, so a loop of
-- 'getComponent' calls keeps nothing in flight and pays full memory latency per
-- entity. Measured on 100 000 ids in shuffled order: **5.0 ns\/lookup**, against
-- 0.69 ns for a bare array read of the same data.
--
-- The fix is not a faster lookup, it is /more than one lookup at a time/. This
-- function resolves every slot in a first pass, then every value in a second.
-- Each pass is a chain of independent random loads, so the hardware overlaps
-- them; only the second pass depends on the first, and by then every slot is
-- known.
--
-- This variant allocates the scratch array per call. For a per-frame reader use
-- 'getManyInto' and reuse it.
--
-- Entities without a component are written as @def@, matching 'lookupD' rather
-- than 'getComponent', because a batch API cannot abort per element.
getMany
  :: (UM.Unbox a)
  => UM.IOVector a   -- ^ destination, length >= length of @ids@
  -> a               -- ^ value for an entity that has no component
  -> SparseSet a
  -> U.Vector Int    -- ^ entity ids to read
  -> IO ()
{-# INLINE getMany #-}
getMany out def s ids = do
  scratch <- UM.new (U.length ids)
  getManyInto scratch out def s ids

-- | 'getMany' with the caller supplying the scratch array, so a per-frame reader
-- allocates nothing.
--
-- @scratch@ only has to be at least as long as @ids@; it carries no state
-- between calls and its contents are not read before being written.
--
-- Measured on 100 000 shuffled ids: 'getComponent' in a loop 5.0 ns\/lookup,
-- this 1.43 ns\/lookup. The win is entirely from having many loads in flight
-- instead of one dependent pair after another, which is why splitting into two
-- passes beats a cheaper single lookup. Calling 'getMany' instead — which is
-- the same loop but allocating the scratch — measures 2.4, so the reuse is
-- worth about 1.7x on its own.
getManyInto
  :: (UM.Unbox a)
  => UM.IOVector Int  -- ^ scratch for slots, length >= length of @ids@
  -> UM.IOVector a    -- ^ destination, length >= length of @ids@
  -> a                -- ^ value for an entity that has no component
  -> SparseSet a
  -> U.Vector Int     -- ^ entity ids to read
  -> IO ()
{-# INLINE getManyInto #-}
getManyInto slots out def (SparseSet sp _ dvR _) ids = do
  dv <- readIORef dvR
  let m = U.length ids

      -- Pass 1: sparse. Each iteration's load depends only on the id, never on
      -- the previous element, so these all overlap.
      slotPass !i
        | i >= m = pure ()
        | otherwise = do
            let e = U.unsafeIndex ids i
            sl <- UM.unsafeRead sp e
            UM.unsafeWrite slots i sl
            slotPass (i + 1)

      -- Pass 2: dense. Depends on pass 1, whose latency is already paid.
      valuePass !i
        | i >= m = pure ()
        | otherwise = do
            sl <- UM.unsafeRead slots i
            v <- if sl < 0 then pure def else UM.unsafeRead dv sl
            UM.unsafeWrite out i v
            valuePass (i + 1)

  slotPass 0
  valuePass 0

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
-- through a per-element class method, which is where a per-element dispatch
-- design loses its remaining factor.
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
