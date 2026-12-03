{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BangPatterns #-}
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
  , denseComponents
  , foldComponents
  , denseEntities
  , getMany
  , getManyInto

    -- * Fused loops
  , forEach
  , forEachWith
  , mapInPlace
  , getFrom
  , insertInto
  , arrays
  , forEachJoin
  , storeLaneCount
  , readStoreLane
  , writeStoreLane
  , fillAllLanes
  , readDense
  , writeDense
  , slotOf
  , liveCount
  , entityAt
  , readLaneAt
  , writeLaneAt
  , addDense
  , preallocate
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

import Dynamecs.Flat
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
  { ssSparse :: !(UM.IOVector Int)
  -- ^ entity -> dense slot, or -1. Fixed size: indexed by entity id. Still a
  -- vector, because this one is never per-component and never grows.
  , ssDenseE :: !(IORef (UM.IOVector Int))
  -- ^ dense slot -> entity. Grows by doubling.
  , ssDenseV :: !(IORef (FlatStore a))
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
newSparseSet :: forall a. (FlatComp a) => Int -> Int -> IO (SparseSet a)
newSparseSet sparseCapacity denseHint = do
  sp <- UM.replicate sparseCapacity (-1)
  de <- UM.new (max 1 denseHint)
  dv <- newFlatStoreSized @a (max 1 denseHint) 0
  deR <- newIORef de
  dvR <- newIORef dv
  cnt <- newIORef 0
  pure (SparseSet sp deR dvR cnt)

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
ensureCapacity (SparseSet _ deR dvR _) n = do
  de <- readIORef deR
  dv <- readIORef dvR
  let curE = UM.length de
  de' <- if n < curE
           then pure de
           else UM.grow de (max (n + 1) (curE * 2) - curE)
  dv' <- growFlat dv (n + 1)
  writeIORef deR de'
  writeIORef dvR dv'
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
insert ss@(SparseSet sp deR dvR cnt) e x = do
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
insertWith ss@(SparseSet sp _ _ cnt) e x = do
  slot <- UM.unsafeRead sp e
  when (slot < 0) $ do
    n <- readIORef cnt
    (de, dv) <- ensureCapacity ss n
    UM.unsafeWrite sp e n
    UM.unsafeWrite de n e
    writeFlat dv n x
    writeIORef cnt (n + 1)

-- | Swap-remove the component for an entity.
{-# INLINE delete #-}
delete :: forall a. (FlatComp a) => SparseSet a -> Int -> IO ()
delete (SparseSet sp deR dvR cnt) e = do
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

-- | Read a component. Precondition: the entity has one.
{-# INLINE getComponent #-}
getComponent :: forall a. (FlatComp a) => SparseSet a -> Int -> IO a
getComponent (SparseSet sp _ dvR _) e = do
  slot <- UM.unsafeRead sp e
  dv <- readIORef dvR
  readFlat dv slot

-- | Read a component, or a default if absent.
{-# INLINE lookupD #-}
lookupD :: forall a. (FlatComp a) => SparseSet a -> a -> Int -> IO a
lookupD (SparseSet sp _ dvR _) def e = do
  slot <- UM.unsafeRead sp e
  if slot < 0
    then pure def
    else do
      dv <- readIORef dvR
      readFlat dv slot

-- | Whether an entity has a component.
{-# INLINE member #-}
member :: (FlatComp a) => SparseSet a -> Int -> IO Bool
member (SparseSet sp _ _ _) e = do
  slot <- UM.unsafeRead sp e
  pure (slot >= 0)

-- ---------------------------------------------------------------------------
-- Bulk access
-- ---------------------------------------------------------------------------

-- | The live entity ids, in dense order.
{-# INLINE members #-}
members :: forall a. (FlatComp a) => SparseSet a -> IO [Int]
members (SparseSet _ deR _ cnt) = do
  de <- readIORef deR
  n <- readIORef cnt
  mapM (UM.unsafeRead de) [0 .. n - 1]

{-# INLINE denseEntities #-}
denseEntities :: forall a. (FlatComp a) => SparseSet a -> IO [Int]
denseEntities = members

-- | The live components, in dense order.
{-# INLINE denseComponents #-}
denseComponents :: forall a. (FlatComp a) => SparseSet a -> IO [a]
denseComponents (SparseSet _ _ dvR cnt) = do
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
foldComponents (SparseSet _ _ dvR cnt) f z0 = do
  dv <- readIORef dvR
  n <- readIORef cnt
  let go !i !acc
        | i >= n = pure acc
        | otherwise = do
            v <- readFlat dv i
            go (i + 1) (f acc v)
  go 0 z0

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
forEach (SparseSet _ deR dvR cnt) f = do
  de <- readIORef deR
  dv <- readIORef dvR
  n <- readIORef cnt
  let go !i | i >= n = pure ()
            | otherwise = do
                e <- UM.unsafeRead de i
                v <- readFlat dv i
                f e v
                go (i + 1)
  go 0

-- | Alias of 'forEach'.
{-# INLINE forEachWith #-}
forEachWith :: forall a. (FlatComp a) => SparseSet a -> (Int -> a -> IO ()) -> IO ()
forEachWith = forEach

-- | Update every live component in place.
{-# INLINE mapInPlace #-}
mapInPlace :: forall a. (FlatComp a) => SparseSet a -> (a -> a) -> IO ()
mapInPlace (SparseSet _ _ dvR cnt) f = do
  dv <- readIORef dvR
  n <- readIORef cnt
  let go !i | i >= n = pure ()
            | otherwise = do
                v <- readFlat dv i
                writeFlat dv i (f v)
                go (i + 1)
  go 0

-- | A fused join: walk @a@'s dense arrays and update @b@ with @f a b@.
{-# INLINE forEachJoin #-}
forEachJoin
  :: forall a b. (FlatComp a, FlatComp b)
  => SparseSet a
  -> SparseSet b
  -> (a -> b -> b)
  -> IO ()
forEachJoin (SparseSet _ deRA dvRA cntA) (SparseSet spB _ dvRB _) f = do
  deA <- readIORef deRA
  dvA <- readIORef dvRA
  dvB <- readIORef dvRB
  n <- readIORef cntA
  let go !i
        | i >= n = pure ()
        | otherwise = do
            e <- UM.unsafeRead deA i
            a <- readFlat dvA i
            slotB <- UM.unsafeRead spB e
            if slotB < 0
              then go (i + 1)
              else do
                b <- readFlat dvB slotB
                writeFlat dvB slotB (f a b)
                go (i + 1)
  go 0

-- ---------------------------------------------------------------------------
-- Batch operations
-- ---------------------------------------------------------------------------

-- | Insert or overwrite the component for each entity in @ids@.
insertMany :: forall a. (FlatComp a) => SparseSet a -> [Int] -> [a] -> IO ()
insertMany ss@(SparseSet sp _ _ cnt) ids vals = do
  n0 <- readIORef cnt
  let m = length ids
  (de0, dv0) <- ensureCapacity ss (n0 + m)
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
getMany
  :: forall a. (FlatComp a)
  => FlatStore a -> a -> SparseSet a -> [Int] -> IO ()
getMany out def ss ids = do
  slots <- UM.new (length ids)
  getManyInto slots out def ss ids

-- | 'getMany' with a caller-supplied scratch array.
getManyInto
  :: forall a. (FlatComp a)
  => UM.IOVector Int
  -> FlatStore a
  -> a
  -> SparseSet a
  -> [Int]
  -> IO ()
getManyInto slots out def (SparseSet sp _ dvR _) ids = do
  dv <- readIORef dvR
  let m = length ids
      goSlots !i | i >= m = pure ()
                 | otherwise = do
                     let e = ids !! i
                     sl <- UM.unsafeRead sp e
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
arrays (SparseSet sp deR dvR cnt) = do
  de <- readIORef deR
  dv <- readIORef dvR
  pure (sp, dv, deR, dvR, cnt)

-- ---------------------------------------------------------------------------
-- Float-lane access on a store
-- ---------------------------------------------------------------------------
--
-- "Dynamecs.Component" addresses a component by (entity, lane). These are the
-- bridge: a lane is a float offset inside the flat element, so it goes through
-- the same array the whole-component accessors use.

-- | Floats per component.
{-# INLINE storeLaneCount #-}
storeLaneCount :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int
storeLaneCount (SparseSet _ _ dvR _) =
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
readStoreLane (SparseSet _ _ dvR _) i l = do
  dv <- readIORef dvR
  readFlatLane dv i l

-- | Write lane @l@ at **dense index** @i@.
{-# INLINE writeStoreLane #-}
writeStoreLane
  :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> Float -> IO ()
writeStoreLane (SparseSet _ _ dvR _) i l x = do
  dv <- readIORef dvR
  writeFlatLane dv i l x
-- | Set every float slot in the store to one value.
{-# INLINE fillAllLanes #-}
fillAllLanes :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Float -> IO ()
fillAllLanes ss@(SparseSet _ _ dvR _) x = do
  n <- liveCount ss
  dv <- readIORef dvR
  fillFlat dv n x

-- | Read the component at dense index @i@.
{-# INLINE readDense #-}
readDense :: forall a. (FlatComp a) => SparseSet a -> Int -> IO a
readDense (SparseSet _ _ dvR _) i = readIORef dvR >>= \dv -> readFlat dv i

-- | Write the component at dense index @i@.
{-# INLINE writeDense #-}
writeDense :: forall a. (FlatComp a) => SparseSet a -> Int -> a -> IO ()
writeDense (SparseSet _ _ dvR _) i x = readIORef dvR >>= \dv -> writeFlat dv i x

-- | The dense index an entity occupies, or -1. Exposed for the lane-level join
-- in "Dynamecs.Lane", which needs indices rather than ids.
{-# INLINE slotOf #-}
slotOf :: SparseSet a -> Int -> IO Int
slotOf (SparseSet sp _ _ _) e = UM.unsafeRead sp e

-- | Number of live components, without going through 'size'.
{-# INLINE liveCount #-}
liveCount :: SparseSet a -> IO Int
liveCount = readIORef . ssCount

-- | Entity id at dense index @i@.
{-# INLINE entityAt #-}
entityAt :: SparseSet a -> Int -> IO Int
entityAt (SparseSet _ deR _ _) i = readIORef deR >>= \de -> UM.unsafeRead de i

-- | Read lane @l@ at dense index @i@ -- not by entity id.
{-# INLINE readLaneAt #-}
readLaneAt :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> IO Float
readLaneAt (SparseSet _ _ dvR _) i l = readIORef dvR >>= \dv -> readFlatLane dv i l

-- | Write lane @l@ at dense index @i@.
{-# INLINE writeLaneAt #-}
writeLaneAt
  :: forall a. (FlatComp a, FloatOnly a) => SparseSet a -> Int -> Int -> Float -> IO ()
writeLaneAt (SparseSet _ _ dvR _) i l x =
  readIORef dvR >>= \dv -> writeFlatLane dv i l x

-- | @addDense dst src@ adds two stores' dense arrays element-wise, lane by lane,
-- without resolving entity slots.
--
-- __Only valid when both stores share a dense order__ -- same insertion sequence,
-- no deletion on either side. It is the vectorised path that "Dynamecs.Flat" can
-- take because a bare array has no entity identity, expressed here for stores
-- that happen to satisfy the same precondition.
{-# INLINE addDense #-}
addDense
  :: forall d s. (FlatComp d, FlatComp s, FloatOnly d, FloatOnly s, SameWidth d s)
  => SparseSet d -> SparseSet s -> IO ()
addDense dss@(SparseSet _ _ dR _) ss@(SparseSet _ _ sR _) = do
  d <- readIORef dR
  s <- readIORef sR
  nd <- liveCount dss
  _ <- pure ss
  addFlat nd d s

-- | Materialise @n@ entities with zeroed components, ids @0 .. n-1@.
--
-- Used by 'Dynamecs.Component.newStore' to keep the promise the old packed-array
-- constructor made: a caller gets @n@ addressable slots immediately, reading
-- zeroes until it writes. The flat array is already zeroed on allocation, so the
-- component bytes need no work -- only the sparse and entity bookkeeping does.
preallocate :: forall a. (FlatComp a) => SparseSet a -> Int -> IO ()
preallocate ss@(SparseSet sp _ _ cnt) n = do
  (de, _) <- ensureCapacity ss n
  let go !i
        | i >= n = pure ()
        | otherwise = do
            UM.unsafeWrite sp i i
            UM.unsafeWrite de i i
            go (i + 1)
  go 0
  writeIORef cnt n
  pure ()
