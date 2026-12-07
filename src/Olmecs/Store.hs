{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE FlexibleContexts #-}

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
module Olmecs.Store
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
  , denseComponents
  , foldComponents
  , denseEntities
  , getMany
  , getManyInto

    -- * Fused loops
  , forEach
  , forEachWith
  , mapInPlace
  , mapInPlaceRange
  , mapInPlaceWithEntity
  , mapInPlaceWithEntityRange
  , getFrom
  , insertInto
  , arrays
  , forEachJoin
  , forEachJoinRange
  , joinAligned
  , alignedWithSource
  , storeLaneCount
  , readStoreLane
  , writeStoreLane
  , fillAllLanes
  , readDense
  , writeDense
  , slotOf
  , liveCount
  , deletedCount
  , storeId
  , entityAt
  , readLaneAt
  , writeLaneAt
  , denseStore
  , entityAndSlotArrays
  , addDense
  , preallocate
  ) where

import Control.Monad (when)
import Data.IORef
import GHC.Exts (Int#, Int(I#))
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

import Olmecs.Flat
-- | A sparse set of components of type @a@, addressed by entity index.
--
-- __No 'UM.Unbox' constraint.__ The component lives in a 'FlatStore' -- a flat
-- byte array laid out from the component's 'Generic' shape -- so any component
-- that is a product of primitive fields works, with no instances to write. That
-- includes the SIMD-shaped two-float case, which is the layout the flat array
-- wants anyway.
--
-- The entity side is a flat @Int@ array rather than a @vector@, for the same
-- reason: one representation for everything, one place where the offset
-- arithmetic can be wrong.
data SparseSet a = SparseSet
  { ssSparse :: !(IORef (UM.IOVector Int))
  -- ^ entity -> dense slot, or -1. Grows on demand, because the allocator hands
  -- out ids without bound and a fixed array here meant an out-of-bounds write
  -- once a world spawned more entities than its declared capacity. Still a
  -- plain Int vector: it is never per-component, so it needs no FlatStore.
  , ssDenseE :: !(IORef (UM.IOVector Int))
  -- ^ dense slot -> entity. Grows by doubling.
  , ssDenseV :: !(IORef (FlatStore a))
  -- ^ dense slot -> component. Grows by doubling.
  , ssCount :: !(IORef Int)
  , ssDeletes :: !(IORef Int)
  -- ^ Total deletions ever performed. The join cache keys on this and the live
  -- count: appends change the count, deletes change this, and while neither
  -- changed only overwrites happened -- which cannot reorder the dense array.
  -- Keeping inserts out of the bookkeeping matters: spawn is the hot path.
  , ssId :: !Int
  -- ^ Unique per store, so a cached pair result cannot be reused for a
  -- different source store that happens to have the same version numbers.
  , ssJoinCache :: !(IORef (Maybe (Int, Int, Int, Int, Int, Bool)))
  -- ^ (source id, source live count, source deletions, own live count, own
  -- deletions, aligned) from the last join. Counts rather than a version
  -- counter: appends change the count and deletes change the delete count, so
  -- inserts need no bookkeeping at all.
  }

{-# NOINLINE nextStoreId #-}
nextStoreId :: IORef Int
nextStoreId = unsafePerformIO (newIORef 0)

freshStoreId :: IO Int
freshStoreId = atomicModifyIORef' nextStoreId (\n -> (n + 1, n))

-- | Default sparse-array capacity. Both arrays grow on demand, so this is only
-- a starting size; a world built with it still works past it.
defaultCapacity :: Int
defaultCapacity = 65536

-- | @newSparseSet sparseCapacity denseHint@. Both the sparse and the dense
-- arrays grow on demand; @sparseCapacity@ and @denseHint@ are only hints, so a
-- store built for one size still works if the world outgrows it.
newSparseSet :: forall a. (FlatComp a) => Int -> Int -> IO (SparseSet a)
newSparseSet sparseCapacity denseHint = do
  sp <- UM.replicate (max sparseCapacity 1) (-1)
  spR <- newIORef sp
  de <- UM.new (max 1 denseHint)
  dv <- newFlatStoreSized @a (max 1 denseHint) 0
  deR <- newIORef de
  dvR <- newIORef dv
  cnt <- newIORef 0
  dels <- newIORef 0
  sid <- freshStoreId
  cache <- newIORef Nothing
  pure (SparseSet spR deR dvR cnt dels sid cache)

-- | Grow the sparse array so that entity index @e@ is addressable, doubling as
-- needed. Returns the array that covers @e@.
--
-- This exists because the allocator hands out ids without bound: a world built
-- with @newWorld 16 ...@ will still be asked to spawn entity 1000. Before this,
-- the sparse array was fixed and 'insert' wrote past its end with
-- @unsafeWrite@, which corrupted the heap (a segfault, measured) rather than
-- reporting anything. Growing here is what makes the declared capacity a hint
-- instead of a hard precondition.
{-# INLINE ensureSparseCapacity #-}
ensureSparseCapacity :: IORef (UM.IOVector Int) -> Int -> IO (UM.IOVector Int)
ensureSparseCapacity spR e = do
  sp <- readIORef spR
  let len = UM.length sp
  if e < len
    then pure sp
    else do
      let newLen = max (e + 1) (len * 2)
      sp' <- UM.grow sp (newLen - len)
      -- The grown tail is uninitialised, and every new slot must say "no
      -- component". Without this, 'insert' reads garbage as a valid dense slot
      -- and writes the component into whichever row that number happens to name:
      -- the live count stops growing and every entity reads back the same value.
      -- Measured before the fix: 200 spawns into a capacity-8 world left count=8
      -- and all 200 entities returning the last value written.
      --
      -- The fill is -1, not 0, because dense slot 0 is a real slot.
      let initTail !i
            | i >= newLen = pure ()
            | otherwise = UM.unsafeWrite sp' i (-1) >> initTail (i + 1)
      initTail len
      writeIORef spR sp'
      pure sp'

-- | Grow both dense arrays so that slot @n@ is writable, doubling as needed.
--
-- The entity array stays a @vector@: it is a flat @Int@ array whose element type
-- needs no 'Generic', and giving it a second implementation would mean two
-- places for the offset arithmetic to go wrong. Only the component array is a
-- 'FlatStore'.
{-# INLINE ensureCapacity #-}
ensureCapacity
  :: forall a. (FlatComp a)
  => SparseSet a -> Int -> IO (UM.IOVector Int, FlatStore a)
ensureCapacity (SparseSet _ deR dvR _ _ _ _) n = do
  de <- readIORef deR
  dv <- readIORef dvR
  let curE = UM.length de
  -- The common case is "there is room"; in that case write nothing back. Both
  -- writes below were happening on every single insert, and on the append path
  -- they store the value that was already there.
  de' <- if n < curE
           then pure de
           else do
             d <- UM.grow de (max (n + 1) (curE * 2) - curE)
             writeIORef deR d
             pure d
  dv' <- if n < flatCapacity dv
           then pure dv
           else do
             v <- growFlat dv (n + 1)
             writeIORef dvR v

             pure v
  pure (de', dv')
-- | Number of live components.
{-# INLINE size #-}
size :: SparseSet a -> IO Int
size = readIORef . ssCount

-- ---------------------------------------------------------------------------
-- Element operations
-- ---------------------------------------------------------------------------

-- | Insert or overwrite the component for an entity.
{-# INLINE insert #-}
insert :: forall a. (FlatComp a) => SparseSet a -> Int -> a -> IO ()
insert ss@(SparseSet spR deR dvR cnt _ _ _) e x = do
  sp <- ensureSparseCapacity spR e
  slot <- UM.unsafeRead sp e
  if slot >= 0
    then do
      dv <- readIORef dvR
      writeFlat dv slot x
    else do
      n <- readIORef cnt
      (de, dv) <- ensureCapacity ss n
      UM.unsafeWrite sp e n
      UM.unsafeWrite de n e
      writeFlat dv n x
      writeIORef cnt (n + 1)
  where _ = deR

-- | Insert if absent, otherwise leave the existing value untouched.
{-# INLINE insertWith #-}
insertWith :: forall a. (FlatComp a) => SparseSet a -> Int -> a -> IO ()
insertWith ss@(SparseSet spR _ _ cnt _ _ _) e x = do
  sp <- ensureSparseCapacity spR e
  slot <- UM.unsafeRead sp e
  when (slot < 0) $ do
    n <- readIORef cnt
    (de, dv) <- ensureCapacity ss n
    UM.unsafeWrite sp e n
    UM.unsafeWrite de n e
    writeFlat dv n x
    writeIORef cnt (n + 1)

-- | Swap-remove the component for an entity.
--
-- An entity id outside the sparse array is simply not in the store, so this is
-- a no-op rather than an unsafe read.
{-# INLINE delete #-}
delete :: forall a. (FlatComp a) => SparseSet a -> Int -> IO ()
delete (SparseSet spR deR dvR cnt dels _ _) e = do
  sp <- readIORef spR
  let len = UM.length sp
  if e < 0 || e >= len
    then pure ()
    else do
      slot <- UM.unsafeRead sp e
      when (slot >= 0) $ do
        de <- readIORef deR
        dv <- readIORef dvR
        n <- readIORef cnt
        let lastSlot = n - 1
        when (slot /= lastSlot) $ do
          lastE <- UM.unsafeRead de lastSlot
          v <- readFlat dv lastSlot
          writeFlat dv slot v
          UM.unsafeWrite de slot lastE
          UM.unsafeWrite sp lastE slot
        UM.unsafeWrite sp e (-1)
        writeIORef cnt lastSlot
        modifyIORef' dels (+ 1)

-- | Read a component. Precondition: the entity has one.
{-# INLINE getComponent #-}
getComponent :: forall a. (FlatComp a) => SparseSet a -> Int -> IO a
getComponent (SparseSet spR _ dvR _ _ _ _) e = do
  sp <- readIORef spR
  slot <- UM.unsafeRead sp e
  dv <- readIORef dvR
  readFlat dv slot

-- | Read a component, or a default if absent.
{-# INLINE lookupD #-}
lookupD :: forall a. (FlatComp a) => SparseSet a -> a -> Int -> IO a
lookupD (SparseSet spR _ dvR _ _ _ _) def e = do
  sp <- readIORef spR
  if e < 0 || e >= UM.length sp
    then pure def
    else do
      slot <- UM.unsafeRead sp e
      if slot < 0
        then pure def
        else do
          dv <- readIORef dvR
          readFlat dv slot

-- | Whether an entity has a component.
{-# INLINE member #-}
member :: (FlatComp a) => SparseSet a -> Int -> IO Bool
member (SparseSet spR _ _ _ _ _ _) e = do
  sp <- readIORef spR
  if e < 0 || e >= UM.length sp
    then pure False
    else do
      slot <- UM.unsafeRead sp e
      pure (slot >= 0)
-- ---------------------------------------------------------------------------
-- Bulk access
-- ---------------------------------------------------------------------------

-- | The live entity ids, in dense order.
{-# INLINE members #-}
members :: forall a. (FlatComp a) => SparseSet a -> IO [Int]
members (SparseSet _ deR _ cnt _ _ _) = do
  de <- readIORef deR
  n <- readIORef cnt
  mapM (UM.unsafeRead de) [0 .. n - 1]

{-# INLINE denseEntities #-}
denseEntities :: forall a. (FlatComp a) => SparseSet a -> IO [Int]
denseEntities = members

-- | The live components, in dense order.
{-# INLINE denseComponents #-}
denseComponents :: forall a. (FlatComp a) => SparseSet a -> IO [a]
denseComponents (SparseSet _ _ dvR cnt _ _ _) = do
  dv <- readIORef dvR
  n <- readIORef cnt
  mapM (readFlat dv) [0 .. n - 1]

-- | Fold every live component into an accumulator, in dense order.
--
-- Strict in the accumulator: without that, a fold over a hundred thousand
-- components builds a hundred thousand thunks and then overflows the stack,
-- which looks like a hang rather than a bug in this function.
--
-- The alternative -- 'denseComponents' and a list fold -- materialises the whole
-- component vector first. This does not, which is the point: it is the primitive
-- a count, a sum, a maximum or an "is any component ..." predicate all want.
{-# INLINE foldComponents #-}
foldComponents :: forall a b. (FlatComp a) => SparseSet a -> (b -> a -> b) -> b -> IO b
foldComponents (SparseSet _ _ dvR cnt _ _ _) f z0 = do
  dv <- readIORef dvR
  n <- readIORef cnt
  -- The index is carried in both units so the leaves never divide; see
  -- 'Olmecs.Flat.flatReadIx'. Advancing by the stride is one add per row.
  let !strideB = compSize @a
      !strideF = strideB `quot` 4
      !endF = n * strideF
      go !fi !bo !acc
        | fi >= endF = pure acc
        | otherwise = do
            v <- readFlatIx dv (asI# fi) (asI# bo)
            go (fi + strideF) (bo + strideB) (f acc v)
  go 0 0 z0

-- | @Int@ to @Int#@, for a strict 'Int' counter that is already unboxed.
{-# INLINE asI# #-}
asI# :: Int -> Int#
asI# (I# i) = i

-- | Read a component from arrays already in hand.
{-# INLINE getFrom #-}
getFrom :: forall a. (FlatComp a) => UM.IOVector Int -> FlatStore a -> Int -> IO a
getFrom sp dv e = do
  slot <- UM.unsafeRead sp e
  readFlat dv slot

-- ---------------------------------------------------------------------------
-- Fused loops
-- ---------------------------------------------------------------------------

-- | Apply a function to every live component, with its entity id.
{-# INLINE forEach #-}
forEach :: forall a. (FlatComp a) => SparseSet a -> (Int -> a -> IO ()) -> IO ()
forEach (SparseSet _ deR dvR cnt _ _ _) f = do
  de <- readIORef deR
  dv <- readIORef dvR
  n <- readIORef cnt
  let !strideB = compSize @a
      !strideF = strideB `quot` 4
      go !i !fi !bo
        | i >= n = pure ()
        | otherwise = do
            e <- UM.unsafeRead de i
            v <- readFlatIx dv (asI# fi) (asI# bo)
            f e v
            go (i + 1) (fi + strideF) (bo + strideB)
  go 0 0 0

-- | Alias of 'forEach'.
{-# INLINE forEachWith #-}
forEachWith :: forall a. (FlatComp a) => SparseSet a -> (Int -> a -> IO ()) -> IO ()
forEachWith = forEach

-- | Update every live component in place.
{-# INLINE mapInPlace #-}
mapInPlace :: forall a. (FlatComp a) => SparseSet a -> (a -> a) -> IO ()
mapInPlace ss f = do
  n <- liveCount ss
  mapInPlaceRange ss 0 n f

-- | Update the half-open dense range @[lo, hi)@ in place.
--
-- The serial path calls this with @0@ and @n@; the parallel path gives each
-- worker its own range. Reading the dense array once per call is what keeps the
-- loop from paying an 'IORef' read per entity.
--
-- The counter is the element position in both units (see
-- 'Olmecs.Flat.flatWriteIx'), so a field access is an indexed load rather than
-- @(i * stride) >> 2@. The four-way unroll stays because GHC does not unroll;
-- it is no longer papering over a divide per field.
{-# INLINE mapInPlaceRange #-}
mapInPlaceRange
  :: forall a. (FlatComp a)
  => SparseSet a -> Int -> Int -> (a -> a) -> IO ()
mapInPlaceRange (SparseSet _ _ dvR _ _ _ _) lo hi f = do
  dv <- readIORef dvR
  let !strideB = compSize @a
      !strideF = strideB `quot` 4
      !endF = hi * strideF
      go !fi !bo
        | fi + 4 * strideF <= endF = do
            let fi0 = asI# fi
                bo0 = asI# bo
                fi1 = asI# (fi + strideF)
                bo1 = asI# (bo + strideB)
                fi2 = asI# (fi + 2 * strideF)
                bo2 = asI# (bo + 2 * strideB)
                fi3 = asI# (fi + 3 * strideF)
                bo3 = asI# (bo + 3 * strideB)
            v0 <- readFlatIx dv fi0 bo0
            writeFlatIx dv fi0 bo0 (f v0)
            v1 <- readFlatIx dv fi1 bo1
            writeFlatIx dv fi1 bo1 (f v1)
            v2 <- readFlatIx dv fi2 bo2
            writeFlatIx dv fi2 bo2 (f v2)
            v3 <- readFlatIx dv fi3 bo3
            writeFlatIx dv fi3 bo3 (f v3)
            go (fi + 4 * strideF) (bo + 4 * strideB)
        | fi >= endF = pure ()
        | otherwise = do
            let fi0 = asI# fi
                bo0 = asI# bo
            v <- readFlatIx dv fi0 bo0
            writeFlatIx dv fi0 bo0 (f v)
            go (fi + strideF) (bo + strideB)
  go (lo * strideF) (lo * strideB)

-- | Decide whether the source dense prefix @deA[0 .. srcCount)@ matches the
-- destination store's, using the destination's join cache. This is the form
-- the group layer needs: it has a 'Source' (id, array, count, deletes), not the
-- source store itself.
{-# INLINE alignedWithSource #-}
alignedWithSource
  :: forall b. (FlatComp b)
  => SparseSet b
  -> Int
  -> Int
  -> Int
  -> UM.IOVector Int
  -> IO Bool
alignedWithSource (SparseSet _ deRB _ cntB delsB _ cacheB)
                  srcId srcCount srcDeletes deA = do
  deB <- readIORef deRB
  nB <- readIORef cntB
  dB <- readIORef delsB
  cache <- readIORef cacheB
  case cache of
    Just (idA', nA', dA', nB', dB', ok)
      | idA' == srcId && nA' == srcCount && dA' == srcDeletes
          && nB' == nB && dB' == dB -> pure ok
    _ -> do
      ok <- if UM.length deB < srcCount then pure False else sameOrder srcCount 0 deA deB
      writeIORef cacheB (Just (srcId, srcCount, srcDeletes, nB, dB, ok))
      pure ok

-- | The dense-prefix comparison itself.
{-# INLINE sameOrder #-}
sameOrder :: Int -> Int -> UM.IOVector Int -> UM.IOVector Int -> IO Bool
sameOrder !nn !i deA deB
  | i >= nn = pure True
  | otherwise = do
      x <- UM.unsafeRead deA i
      y <- UM.unsafeRead deB i
      if x == y then sameOrder nn (i + 1) deA deB else pure False

-- | Decide whether two stores share the same dense prefix, using the
-- destination store's join cache.
--
-- Split out from 'forEachJoin' so the parallel path can make the decision once,
-- before any workers start, instead of racing on the cache from each chunk.
{-# INLINE joinAligned #-}
joinAligned
  :: forall a b. (FlatComp a, FlatComp b)
  => SparseSet a
  -> SparseSet b
  -> IO Bool
joinAligned (SparseSet _ deRA _ cntA delsA idA _) sb = do
  deA <- readIORef deRA
  n <- readIORef cntA
  dA <- readIORef delsA
  alignedWithSource sb idA n dA deA

-- | The aligned half of a join: both stores share the dense order over the
-- first @hi@ rows, so row @i@ of one is row @i@ of the other. Each side keeps
-- its own position in both units, because the two component types may have
-- different widths.
{-# INLINE joinAlignedRange #-}
joinAlignedRange
  :: forall a b. (FlatComp a, FlatComp b)
  => FlatStore a
  -> FlatStore b
  -> Int
  -> Int
  -> (a -> b -> b)
  -> IO ()
joinAlignedRange dvA dvB lo hi f = do
  let !strideA = compSize @a
      !strideFA = strideA `quot` 4
      !strideB = compSize @b
      !strideFB = strideB `quot` 4
      !endFA = hi * strideFA
      go !fa !ba !fb !bb
        | fa + 4 * strideFA <= endFA = do
            let fa0 = asI# fa
                ba0 = asI# ba
                fb0 = asI# fb
                bb0 = asI# bb
                fa1 = asI# (fa + strideFA)
                ba1 = asI# (ba + strideA)
                fb1 = asI# (fb + strideFB)
                bb1 = asI# (bb + strideB)
                fa2 = asI# (fa + 2 * strideFA)
                ba2 = asI# (ba + 2 * strideA)
                fb2 = asI# (fb + 2 * strideFB)
                bb2 = asI# (bb + 2 * strideB)
                fa3 = asI# (fa + 3 * strideFA)
                ba3 = asI# (ba + 3 * strideA)
                fb3 = asI# (fb + 3 * strideFB)
                bb3 = asI# (bb + 3 * strideB)
            a0 <- readFlatIx dvA fa0 ba0
            b0 <- readFlatIx dvB fb0 bb0
            writeFlatIx dvB fb0 bb0 (f a0 b0)
            a1 <- readFlatIx dvA fa1 ba1
            b1 <- readFlatIx dvB fb1 bb1
            writeFlatIx dvB fb1 bb1 (f a1 b1)
            a2 <- readFlatIx dvA fa2 ba2
            b2 <- readFlatIx dvB fb2 bb2
            writeFlatIx dvB fb2 bb2 (f a2 b2)
            a3 <- readFlatIx dvA fa3 ba3
            b3 <- readFlatIx dvB fb3 bb3
            writeFlatIx dvB fb3 bb3 (f a3 b3)
            go (fa + 4 * strideFA) (ba + 4 * strideA)
               (fb + 4 * strideFB) (bb + 4 * strideB)
        | fa >= endFA = pure ()
        | otherwise = do
            let fa0 = asI# fa
                ba0 = asI# ba
                fb0 = asI# fb
                bb0 = asI# bb
            a <- readFlatIx dvA fa0 ba0
            b <- readFlatIx dvB fb0 bb0
            writeFlatIx dvB fb0 bb0 (f a b)
            go (fa + strideFA) (ba + strideA) (fb + strideFB) (bb + strideB)
  go (lo * strideFA) (lo * strideA) (lo * strideFB) (lo * strideB)

-- | The range half of 'forEachJoin'. The alignment decision is passed in, so
-- no worker touches the join cache.
{-# INLINE forEachJoinRange #-}
forEachJoinRange
  :: forall a b. (FlatComp a, FlatComp b)
  => SparseSet a
  -> SparseSet b
  -> Int
  -> Int
  -> Bool
  -> (a -> b -> b)
  -> IO ()
forEachJoinRange (SparseSet _ deRA dvRA _ _ _ _)
                 (SparseSet spBR _ dvRB _ _ _ _) lo hi aligned f =
  if aligned
    then do
      dvA <- readIORef dvRA
      dvB <- readIORef dvRB
      joinAlignedRange dvA dvB lo hi f
    else do
      deA <- readIORef deRA
      spB <- readIORef spBR
      dvA <- readIORef dvRA
      dvB <- readIORef dvRB
      let goPaired !i
            | i >= hi = pure ()
            | otherwise = do
                e <- UM.unsafeRead deA i
                a <- readFlat dvA i
                slotB <- if e < UM.length spB then UM.unsafeRead spB e else pure (-1)
                if slotB < 0
                  then goPaired (i + 1)
                  else do
                    b <- readFlat dvB slotB
                    writeFlat dvB slotB (f a b)
                    goPaired (i + 1)
      goPaired lo

-- | A fused join: walk @a@'s dense arrays and update @b@ with @f a b@.
--
-- This is the hot path, so it deliberately keeps its own array reads and
-- alignment check rather than calling 'joinAligned' and 'forEachJoinRange':
-- the split version costs an extra few percent in the 10k-entity benchmarks.
-- The range version beside it is for the parallel path, which makes the
-- alignment decision once, outside the workers.
{-# INLINE forEachJoin #-}
forEachJoin
  :: forall a b. (FlatComp a, FlatComp b)
  => SparseSet a
  -> SparseSet b
  -> (a -> b -> b)
  -> IO ()
forEachJoin (SparseSet _ deRA dvRA cntA delsA idA _)
            (SparseSet spBR deRB dvRB cntB delsB _ cacheB) f = do
  spB <- readIORef spBR
  deA <- readIORef deRA
  deB <- readIORef deRB
  dvA <- readIORef dvRA
  dvB <- readIORef dvRB
  n <- readIORef cntA
  nB <- readIORef cntB
  dA <- readIORef delsA
  dB <- readIORef delsB
  cache <- readIORef cacheB
  aligned <- case cache of
    Just (idA', nA', dA', nB', dB', ok)
      | idA' == idA && nA' == n && dA' == dA && nB' == nB && dB' == dB -> pure ok
    _ -> do
      ok <- if UM.length deB < n then pure False else sameOrder n 0 deA deB
      writeIORef cacheB (Just (idA, n, dA, nB, dB, ok))
      pure ok
  if aligned
    then joinAlignedRange dvA dvB 0 n f
    else do
      let goPaired !i
            | i >= n = pure ()
            | otherwise = do
                e <- UM.unsafeRead deA i
                a <- readFlat dvA i
                slotB <- if e < UM.length spB then UM.unsafeRead spB e else pure (-1)
                if slotB < 0
                  then goPaired (i + 1)
                  else do
                    b <- readFlat dvB slotB
                    writeFlat dvB slotB (f a b)
                    goPaired (i + 1)
      goPaired 0
 where
  -- The bound is the source's row count, so the two dense arrays are only
  -- compared over that prefix.
  sameOrder !nn !i deA deB
    | i >= nn = pure True
    | otherwise = do
        x <- UM.unsafeRead deA i
        y <- UM.unsafeRead deB i
        if x == y then sameOrder nn (i + 1) deA deB else pure False

-- | Update every live component in place, with its entity id.
--
-- This is the loop behind a pure @(Entity, c) -> c@ group. It avoids the generic
-- group path (which reads each store's 'IORef' once per entity) and is the
-- serial and range form of the same loop.
{-# INLINE mapInPlaceWithEntity #-}
mapInPlaceWithEntity
  :: forall a. (FlatComp a)
  => SparseSet a -> (Int -> a -> a) -> IO ()
mapInPlaceWithEntity ss f = do
  n <- liveCount ss
  mapInPlaceWithEntityRange ss 0 n f

{-# INLINE mapInPlaceWithEntityRange #-}
mapInPlaceWithEntityRange
  :: forall a. (FlatComp a)
  => SparseSet a -> Int -> Int -> (Int -> a -> a) -> IO ()
mapInPlaceWithEntityRange (SparseSet _ deR dvR _ _ _ _) lo hi f = do
  de <- readIORef deR
  dv <- readIORef dvR
  let !strideB = compSize @a
      !strideF = strideB `quot` 4
      go !i !fi !bo
        | i >= hi = pure ()
        | otherwise = do
            e <- UM.unsafeRead de i
            v <- readFlatIx dv (asI# fi) (asI# bo)
            writeFlatIx dv (asI# fi) (asI# bo) (f e v)
            go (i + 1) (fi + strideF) (bo + strideB)
  go lo (lo * strideF) (lo * strideB)

-- ---------------------------------------------------------------------------
-- Batch operations
-- ---------------------------------------------------------------------------

-- | Insert or overwrite the component for each entity in @ids@.
insertMany :: forall a. (FlatComp a) => SparseSet a -> [Int] -> [a] -> IO ()
{-# INLINE insertMany #-}
insertMany ss@(SparseSet spR _ _ cnt _ _ _) ids vals = do
  n0 <- readIORef cnt
  let m = length ids
  (de0, dv0) <- ensureCapacity ss (n0 + m)
  -- grow once for the largest id, so the per-element loop needs no check
  sp <- case ids of
          [] -> readIORef spR
          _ -> ensureSparseCapacity spR (maximum ids)
  let go [] [] n = pure n
      go (e : es) (x : xs) n = do
        slot <- UM.unsafeRead sp e
        if slot >= 0
          then writeFlat dv0 slot x >> go es xs n
          else do
            UM.unsafeWrite sp e n
            UM.unsafeWrite de0 n e
            writeFlat dv0 n x
            go es xs (n + 1)
      go _ _ n = pure n
  n' <- go ids vals n0
  writeIORef cnt n'

-- | Read the component for each entity in @ids@, writing results into @out@.
{-# INLINE getMany #-}
getMany
  :: forall a. (FlatComp a)
  => FlatStore a -> a -> SparseSet a -> [Int] -> IO ()
getMany out def ss ids = do
  slots <- UM.new (length ids)
  getManyInto slots out def ss ids

-- | 'getMany' with a caller-supplied scratch array.
{-# INLINE getManyInto #-}
getManyInto
  :: forall a. (FlatComp a)
  => UM.IOVector Int
  -> FlatStore a
  -> a
  -> SparseSet a
  -> [Int]
  -> IO ()
getManyInto slots out def (SparseSet spR _ dvR _ _ _ _) ids = do
  dv <- readIORef dvR
  sp <- readIORef spR
  let len = UM.length sp
      m = length ids
      goSlots !i | i >= m = pure ()
                 | otherwise = do
                     let e = ids !! i
                     sl <- if e >= 0 && e < len then UM.unsafeRead sp e else pure (-1)
                     UM.unsafeWrite slots i sl
                     goSlots (i + 1)
      goVals !i | i >= m = pure ()
                | otherwise = do
                    sl <- UM.unsafeRead slots i
                    v <- if sl < 0 then pure def else readFlat dv sl
                    writeFlat out i v
                    goVals (i + 1)
  goSlots 0
  goVals 0

-- | Insert into arrays already in hand.
{-# INLINE insertInto #-}
insertInto
  :: forall a. (FlatComp a)
  => UM.IOVector Int
  -> IORef (UM.IOVector Int)
  -> IORef (FlatStore a)
  -> IORef Int
  -> Int
  -> a
  -> IO ()
insertInto sp deR dvR cnt e x = do
  slot <- UM.unsafeRead sp e
  if slot >= 0
    then do
      dv <- readIORef dvR
      writeFlat dv slot x
    else do
      n <- readIORef cnt
      de <- readIORef deR
      dv <- readIORef dvR
      let curE = UM.length de
      de' <- if n < curE
               then pure de
               else UM.grow de (max (n + 1) (curE * 2) - curE)
      dv' <- growFlat dv (n + 1)
      writeIORef deR de'
      writeIORef dvR dv'
      UM.unsafeWrite sp e n
      UM.unsafeWrite de' n e
      writeFlat dv' n x
      writeIORef cnt (n + 1)

-- | The store's arrays, for a fused loop that wants to do its own indexing.
{-# INLINE arrays #-}
arrays
  :: forall a. (FlatComp a)
  => SparseSet a
  -> IO (UM.IOVector Int, FlatStore a, IORef (UM.IOVector Int), IORef (FlatStore a), IORef Int)
arrays (SparseSet spR deR dvR cnt _ _ _) = do
  sp <- readIORef spR
  dv <- readIORef dvR
  pure (sp, dv, deR, dvR, cnt)

-- ---------------------------------------------------------------------------
-- Float-lane access on a store
-- ---------------------------------------------------------------------------
--
-- "Olmecs.Component" addresses a component by (entity, lane). These are the
-- bridge: a lane is a float offset inside the flat element, so it goes through
-- the same array the whole-component accessors use.

-- | Floats per component.
{-# INLINE storeLaneCount #-}
storeLaneCount :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int
storeLaneCount (SparseSet _ _ dvR _ _ _ _) =
  -- The lane count is a compile-time fact; reading it from the store would need
  -- IO for no reason.
  compSize @a `quot` 4

-- | Read lane @l@ at **dense index** @i@.
--
-- The index here is a dense slot, not an entity id. That matches the old
-- @Store@ interface -- which walked a packed array where the two coincided --
-- and it is the only reading under which a lane write is well defined on a store
-- that has never had anything inserted. Entity-addressed access is
-- 'getComponent'; dense-index access is this.
{-# INLINE readStoreLane #-}
readStoreLane :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> IO Float
readStoreLane (SparseSet _ _ dvR _ _ _ _) i l = do
  dv <- readIORef dvR
  readFlatLane dv i l

-- | Write lane @l@ at **dense index** @i@.
{-# INLINE writeStoreLane #-}
writeStoreLane
  :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> Float -> IO ()
writeStoreLane (SparseSet _ _ dvR _ _ _ _) i l x = do
  dv <- readIORef dvR
  writeFlatLane dv i l x
-- | Set every float slot in the store to one value.
{-# INLINE fillAllLanes #-}
fillAllLanes :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Float -> IO ()
fillAllLanes ss@(SparseSet _ _ dvR _ _ _ _) x = do
  n <- liveCount ss
  dv <- readIORef dvR
  fillFlat dv n x

-- | Read the component at dense index @i@.
{-# INLINE readDense #-}
readDense :: forall a. (FlatComp a) => SparseSet a -> Int -> IO a
readDense (SparseSet _ _ dvR _ _ _ _) i = readIORef dvR >>= \dv -> readFlat dv i

-- | Write the component at dense index @i@.
{-# INLINE writeDense #-}
writeDense :: forall a. (FlatComp a) => SparseSet a -> Int -> a -> IO ()
writeDense (SparseSet _ _ dvR _ _ _ _) i x = readIORef dvR >>= \dv -> writeFlat dv i x

-- | The dense index an entity occupies, or -1. Exposed for the lane-level join
-- in "Olmecs.Lane", which needs indices rather than ids.
{-# INLINE slotOf #-}
slotOf :: SparseSet a -> Int -> IO Int
slotOf (SparseSet spR _ _ _ _ _ _) e = do
  sp <- readIORef spR
  if e < 0 || e >= UM.length sp then pure (-1) else UM.unsafeRead sp e

-- | Number of live components, without going through 'size'.
{-# INLINE liveCount #-}
liveCount :: SparseSet a -> IO Int
liveCount = readIORef . ssCount

-- | How many deletions the store has performed. Together with the live count
-- this is the reorder key used by the alignment cache: appends change the
-- count, deletes change this one, and while neither changed only overwrites
-- happened, which cannot move a dense slot.
{-# INLINE deletedCount #-}
deletedCount :: SparseSet a -> IO Int
deletedCount = readIORef . ssDeletes

-- | Stable identity of a store, used to skip an alignment check when the
-- source and target are literally the same store.
{-# INLINE storeId #-}
storeId :: SparseSet a -> Int
storeId = ssId

-- | Entity id at dense index @i@.
{-# INLINE entityAt #-}
entityAt :: SparseSet a -> Int -> IO Int
entityAt (SparseSet _ deR _ _ _ _ _) i = readIORef deR >>= \de -> UM.unsafeRead de i

-- | The store's dense component array, for a fused loop that reads and writes
-- lanes itself.
--
-- Reading it once and then calling 'readFlatLane'/'writeFlatLane' directly is
-- what 'Olmecs.Lane.cmapVStore' does. Going through 'readLaneAt' per lane
-- means a 'readIORef' per lane -- four IORef reads per entity for a two-lane
-- component -- and that was most of that loop's cost.
{-# INLINE denseStore #-}
denseStore :: SparseSet a -> IO (FlatStore a)
denseStore (SparseSet _ _ dvR _ _ _ _) = readIORef dvR

-- | The entity and sparse arrays, for a loop that resolves slots itself.
--
-- 'Olmecs.Lane.cmapVStore' reads the entity at dense index @i@ from the source store and
-- looks it up in the sparse array of the destination. Doing that through
-- 'entityAt' and 'slotOf' costs one 'readIORef' each, per entity; both arrays
-- are read once here instead. Same loop, measured 5.9 -> 3.3 ns/entity on
-- 10 000 two-float entities.
{-# INLINE entityAndSlotArrays #-}
entityAndSlotArrays :: SparseSet a -> IO (UM.IOVector Int, UM.IOVector Int)
entityAndSlotArrays (SparseSet spR deR _ _ _ _ _) = do
  sp <- readIORef spR
  de <- readIORef deR
  pure (sp, de)

-- | Read lane @l@ at dense index @i@ -- not by entity id.
{-# INLINE readLaneAt #-}
readLaneAt :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> IO Float
readLaneAt (SparseSet _ _ dvR _ _ _ _) i l = readIORef dvR >>= \dv -> readFlatLane dv i l

-- | Write lane @l@ at dense index @i@.
{-# INLINE writeLaneAt #-}
writeLaneAt
  :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> Float -> IO ()
writeLaneAt (SparseSet _ _ dvR _ _ _ _) i l x =
  readIORef dvR >>= \dv -> writeFlatLane dv i l x

-- | @addDense dst src@ adds two stores' dense arrays element-wise, lane by lane,
-- without resolving entity slots.
--
-- __Only valid when both stores share a dense order__ -- same insertion sequence,
-- no deletion on either side. It is the vectorised path that "Olmecs.Flat" can
-- take because a bare array has no entity identity, expressed here for stores
-- that happen to satisfy the same precondition.
{-# INLINE addDense #-}
addDense
  :: forall d s. (FlatComp d, FlatComp s, FloatOnly d, FloatOnly s, SameWidth d s)
  => SparseSet d -> SparseSet s -> IO ()
addDense dss@(SparseSet _ _ dR _ _ _ _) ss@(SparseSet _ _ sR _ _ _ _) = do
  d <- readIORef dR
  s <- readIORef sR
  nd <- liveCount dss
  _ <- pure ss
  addFlat nd d s

-- | Materialise @n@ entities with zeroed components, ids @0 .. n-1@.
--
-- Used by 'Olmecs.Component.newStore' to keep the promise the old packed-array
-- constructor made: a caller gets @n@ addressable slots immediately, reading
-- zeroes until it writes. The flat array is already zeroed on allocation, so the
-- component bytes need no work -- only the sparse and entity bookkeeping does.
{-# INLINE preallocate #-}
preallocate :: forall a. (FlatComp a) => SparseSet a -> Int -> IO ()
preallocate ss@(SparseSet spR _ _ cnt _ _ _) n = do
  (de, _) <- ensureCapacity ss n
  sp <- ensureSparseCapacity spR (n - 1)
  let go !i
        | i >= n = pure ()
        | otherwise = do
            UM.unsafeWrite sp i i
            UM.unsafeWrite de i i
            go (i + 1)
  go 0
  writeIORef cnt n
  pure ()
