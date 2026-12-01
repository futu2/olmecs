{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | One store type for every component, with the storage chosen for you.
--
-- == The problem this solves
--
-- Before this module the library had six storages and the user had to pick:
-- @SparseSet@, @Arch@, @Arch2@, @ArchN@, @Simd2@, @SoaArch@. They do not share
-- an interface, so choosing one locked a program into it, and the choice
-- required knowing how the library is implemented rather than what the program
-- needs.
--
-- This module gives one type:
--
-- > data Position = Position !Float !Float deriving (Generic)
-- > data Velocity = Velocity !Float !Float deriving (Generic)
-- >
-- > data World = World (Store Position) (Store Velocity) deriving (Generic)
--
-- 'Store' picks its representation from the component's 'Generic' shape:
--
-- | component shape | storage |
-- |---|---|
-- | exactly two @Float@ fields | packed float array, four floats per @addps@ |
-- | anything else | sparse set, one entity per slot |
--
-- Nothing about the component type changes, and the user never names a storage.
--
-- == Zero cost
--
-- The selection is a /compile-time/ fact, not a runtime test. @'StorageOf'
-- Position@ reduces to 'Dynamecs.SimdLanes.FloatArr', so a join over two
-- SIMD-shaped components compiles to the same loop as calling
-- 'Dynamecs.SimdLanes.addFloatArr' by hand. Checked by disassembly: no @call@,
-- no branch on the storage.
--
-- == Two traps this design avoids
--
-- __1. A store needs a phantom component parameter.__ An array backing
-- @Position@ and one backing @Velocity@ must not share a type, or the field
-- lookup in "Dynamecs.Focus" — which keys on the store type — cannot tell them
-- apart and silently returns the first match. Both 'FloatArr' and 'SparseArr'
-- carry @c@. Found the hard way: without it, a world of @Position@ and
-- @Velocity@ read @Position@'s array for both.
--
-- __2. A type family may not nest another family's application.__
-- @IsPair (Rep c)@ is rejected without @UndecidableInstances@, because the
-- argument is itself a type-family application. It is on, and the reduction is
-- load-bearing for this whole module.
module Dynamecs.Component
  ( -- * Stores
    Store (..)

    -- * Construction
  , newStore
  , newSparseStore
  , storeCapacity
  , storeLanes

    -- * The storage this component gets
  , StorageOf
  , IsPairFloat
  , IsPairFloatRep

    -- * Single-entity access
  , ReadFloat
  , readStore
  , writeStore
  , fillStore

    -- * The vectorised join
  , PackedFloat (..)
  , cmapV
  , cmap
  , LaneOp
  , laneAdd
  , laneSub
  , laneMul
  , laneDiv
  , laneMax
  , laneMin
  , laneOther
  , ElemOf
  , readSparseStore
  , writeSparseStore

    -- * Escape hatches for the sparse representation
  , SparseArr (..)
  ) where

import Data.Kind (Type)
import Data.Void (Void)
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Generics

import Dynamecs.Lane (LaneOp, laneAdd, laneDiv, laneMax, laneMin,
                     laneMul, laneOther, laneSub)
import qualified Dynamecs.Lane as Lo
import qualified Dynamecs.SimdLanes as SL
import qualified Data.Vector.Unboxed as U
import qualified Dynamecs.Store as S

-- ---------------------------------------------------------------------------
-- Shape detection
-- ---------------------------------------------------------------------------

-- | Is @c@ a record of exactly two @Float@ fields?
--
-- A type family over 'Rep' rather than overlapping instances, so it reduces
-- inside a type signature. That is what lets 'StorageOf' pick a representation
-- without a class constraint appearing at the use site.
type family IsPairFloat (c :: Type) :: Bool where
  IsPairFloat c = IsPairFloatRep (Rep c)

-- | Match the full @D1 (C1 (S1 :*: S1))@ shape of a two-field record, with
-- 'Rec0' @Float@ at both leaves.
--
-- Field metadata (name, strictness, selector) is quantified in the pattern, so
-- @data Position = Position !Float !Float@ and
-- @data Position = Position { px, py :: Float }@ both match.
type family IsPairFloatRep (f :: Type -> Type) :: Bool where
  IsPairFloatRep
    (M1 D d (M1 C k (S1 s (Rec0 Float) :*: S1 t (Rec0 Float)))) = 'True
  IsPairFloatRep f = 'False

-- ---------------------------------------------------------------------------
-- The storage a component gets
-- ---------------------------------------------------------------------------

-- | The array type that backs component @c@.
type family StorageOf (c :: Type) :: Type where
  StorageOf c = StorageOfRep (IsPairFloat c) c

type family StorageOfRep (pair :: Bool) (c :: Type) :: Type where
  StorageOfRep 'True c = SL.FloatArr c
  StorageOfRep 'False c = SparseArr c

-- | Sparse storage: an entity-id indexed set, one component per slot.
newtype SparseArr c = SparseArr (S.SparseSet c)

-- | The user-facing store. Its representation is chosen by 'StorageOf'.
newtype Store c = Store (StorageOf c)

-- ---------------------------------------------------------------------------
-- Construction
-- ---------------------------------------------------------------------------

-- | Allocate a store for @n@ entities.
--
-- A two-@Float@ component gets a packed float array; anything else needs
-- 'newSparseStore', because a sparse set needs two capacities and this
-- signature only has one.
-- The `IsPairFloat c ~ 'True` constraint is what makes `StorageOf c` reduce to
-- `FloatArr c`; without it the constructor's argument type is the unreduced
-- family and does not match.
newStore :: forall c. (IsPairFloat c ~ 'True) => Int -> IO (Store c)
newStore n = Store <$> SL.newFloatArr n SL.lanes2

-- | Allocate a sparse-backed store.
--
-- @newSparseStore sparseCapacity denseHint@: the sparse array is indexed by
-- entity id and must cover the id space; the dense arrays only need to hold the
-- live count.
--
-- == The component must derive Generic
--
-- @IsPairFloat c@ reduces through @Rep c@, and a type with no 'Generic'
-- instance — @Float@, @Int@, a newtype without @deriving Generic@ — has no
-- @Rep@ at all, so the family gets stuck rather than reducing to @'False@.
--
-- That is why 'Generic c' appears in the constraint: automatic storage
-- selection requires @deriving Generic@ on the component. There is
-- deliberately no escape hatch for plain unboxed values, because such a
-- component's 'StorageOf' is not reducible either, so no constructor could
-- produce it. If a world needs a bare @Float@ component, use
-- "Dynamecs.Store" directly for that one.
newSparseStore
  :: forall c. (U.Unbox c, Generic c, IsPairFloat c ~ 'False)
  => Int -> Int -> IO (Store c)
newSparseStore sparseCap denseHint =
  Store . SparseArr <$> S.newSparseSet sparseCap denseHint

-- | Capacity in entities.
storeCapacity :: forall c. StoreRep (StorageOf c) => Store c -> IO Int
storeCapacity (Store a) = pure (storeCapacityOf a)

-- | Operations that differ per representation.
--
-- This has to be a class, not a type family: @StorageOf c@ is non-injective, so
-- a function that pattern-matches @Store c@'s payload cannot recover which case
-- it is in. Instances can, because each one is written for a concrete
-- representation.
class StoreRep a where
  storeCapacityOf :: a -> Int
  storeLanesOf :: a -> Int
  fillStoreOf :: a -> Float -> IO ()

instance StoreRep (SL.FloatArr c) where
  storeCapacityOf (SL.FloatArr _ cap _ _) = cap
  storeLanesOf (SL.FloatArr _ _ l _) = l
  fillStoreOf (SL.FloatArr (I# n) _ (I# lanes) b) (F# x) = IO $ \s0 ->
    let pa = mutableByteArrayContents# b
        nfloat = n *# lanes
        go !(I# i) s
          | isTrue# (i >=# nfloat) = s
          | otherwise = go (I# (i +# 1#)) (writeFloatOffAddr# pa i x s)
    in (# go (I# 0#) s0, () #)

instance StoreRep (SparseArr c) where
  storeCapacityOf (SparseArr _) = 0
  storeLanesOf (SparseArr _) = 1
  fillStoreOf (SparseArr _) _ =
    error "Dynamecs.Component.fillStore: not defined for sparse components"

-- | Lanes per entity: 2 for a SIMD-shaped component, 1 for a sparse one.
storeLanes :: forall c. StoreRep (StorageOf c) => Store c -> Int
storeLanes (Store a) = storeLanesOf a

-- | Fill every lane of every entity with a constant.
fillStore :: forall c. StoreRep (StorageOf c) => Store c -> Float -> IO ()
fillStore (Store a) = fillStoreOf a

-- | Read lane @l@ of entity @i@, for a SIMD-shaped component.
readStore :: forall c. ReadFloat (StorageOf c) => Store c -> Int -> Int -> IO Float
readStore (Store a) i l = readFloatOf a i l

class ReadFloat a where
  readFloatOf :: a -> Int -> Int -> IO Float
  writeFloatOf :: a -> Int -> Int -> Float -> IO ()

instance ReadFloat (SL.FloatArr c) where
  readFloatOf = SL.readFloatArr
  writeFloatOf = SL.writeFloatArr

instance ReadFloat (SparseArr c) where
  readFloatOf (SparseArr _) _ _ =
    error "Dynamecs.Component.readStore: this component is stored sparsely; \
          \use Dynamecs.Store.getComponent"
  writeFloatOf (SparseArr _) _ _ _ =
    error "Dynamecs.Component.writeStore: this component is stored sparsely"

-- | Write lane @l@ of entity @i@, for a SIMD-shaped component.
writeStore :: forall c. ReadFloat (StorageOf c) => Store c -> Int -> Int -> Float -> IO ()
writeStore (Store a) i l x = writeFloatOf a i l x

-- ---------------------------------------------------------------------------
-- Sparse-component access
-- ---------------------------------------------------------------------------

-- | The component a representation stores.
--
-- For @SparseArr c@ it is @c@; for a SIMD array there is no single component
-- value (only lanes), so it is 'Void'. That makes 'readSparseStore' unusable on
-- a SIMD store by construction rather than by a runtime error.
type family ElemOf a :: Type where
  ElemOf (SparseArr c) = c
  ElemOf (SL.FloatArr c) = Void

-- | Assert that a component's storage is the sparse one, and that reading a
-- component back gives the component type.
--
-- The two are separate facts: @'ElemOf' ('StorageOf' c) ~ c@ is what makes the
-- read total, and it only holds for a sparse-stored component. A SIMD-stored
-- component has @'ElemOf' ... ~ 'Void'@, so passing one here is a type error
-- rather than a runtime surprise.
class SparseComponent c where
  sparseRep :: Store c -> SparseArr c

-- The instance only exists when the storage really is the sparse one, so a
-- SIMD-stored component has no instance and the call does not typecheck.
instance (U.Unbox c, StorageOf c ~ SparseArr c) => SparseComponent c where
  sparseRep (Store a) = a

-- | Read a sparse-stored component by entity id.
readSparseStore
  :: forall c. (U.Unbox c, StorageOf c ~ SparseArr c)
  => Store c -> Int -> IO c
readSparseStore s e = readSparseOf (sparseRep s :: SparseArr c) e

-- | Write a sparse-stored component by entity id.
writeSparseStore
  :: forall c. (U.Unbox c, StorageOf c ~ SparseArr c)
  => Store c -> Int -> c -> IO ()
writeSparseStore s e v = writeSparseOf (sparseRep s :: SparseArr c) e v

class SparseRep a where
  readSparseOf :: a -> Int -> IO (ElemOf a)
  writeSparseOf :: a -> Int -> ElemOf a -> IO ()

instance (U.Unbox c) => SparseRep (SparseArr c) where
  readSparseOf (SparseArr s) e = S.getComponent s e
  writeSparseOf (SparseArr s) e v = S.insert s e v

instance SparseRep (SL.FloatArr c) where
  readSparseOf _ = error "Dynamecs.Component.readSparseStore: this component is \
                         \stored in SIMD form; use readStore"
  writeSparseOf _ _ = error "Dynamecs.Component.writeSparseStore: SIMD form"


-- ---------------------------------------------------------------------------
-- General component transformation
-- ---------------------------------------------------------------------------

-- | A component that is exactly two @Float@ lanes, and knows how to move
-- between itself and them.
--
-- This is the contract that lets a transformation run over packed storage: the
-- array holds floats, not component values, so the only functions that can
-- apply are those expressible per lane. Declaring @PackedFloat@ is the
-- component's promise that it can.
class PackedFloat c where
  -- | Build a component from its two lanes.
  fromLanes :: Float -> Float -> c
  -- | Split a component into its two lanes.
  toLanes :: c -> (Float, Float)

-- | The @Generic@ witness behind 'PackedFloat': match the exact two-float
-- record shape and convert to and from its lanes.
--
-- A single instance, not a chain of overlapping ones. Overlap would let a
-- component with extra fields match accidentally; the exact shape match means a
-- three-float record has no instance and the error names the real problem.
class GPair (f :: Type -> Type) where
  gFromPair :: Float -> Float -> f p
  gToPair :: f p -> (Float, Float)

instance GPair
  (M1 D d (M1 C k (S1 s (Rec0 Float) :*: S1 t (Rec0 Float)))) where
  {-# INLINE gFromPair #-}
  gFromPair a b = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  {-# INLINE gToPair #-}
  gToPair (M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))) = (a, b)

-- | Every two-float @Generic@ record is 'PackedFloat', with no instance to
-- write by hand.
--
-- The constraint @'IsPairFloat' c ~ 'True@ is what makes @'Rep' c@ reduce to the
-- shape 'GPair' matches; without it the generic conversion would not typecheck.
instance (Generic c, IsPairFloat c ~ 'True, GPair (Rep c)) => PackedFloat c where
  {-# INLINE fromLanes #-}
  fromLanes a b = to (gFromPair @(Rep c) a b)
  {-# INLINE toLanes #-}
  toLanes c = gToPair @(Rep c) (from c)

-- ---------------------------------------------------------------------------
-- Two transforms
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Named lane operations
-- ---------------------------------------------------------------------------

-- | @cmapV op dst src@ sets @dst[e] = dst[e] `op` src[e]@ for every entity,
-- four floats per instruction.
--
-- This is the vectorised path. @op@ names one of the operations GHC has an
-- instruction for, and it is resolved to a concrete @FloatX4#@ function before
-- the loop, so the loop body is one @addps@\/@subps@\/@mulps@\/@divps@ with no
-- branch:
--
-- > cmapV laneAdd pos vel   -- addps
-- > cmapV laneMul pos vel   -- mulps
-- > cmapV (laneOther max) p v  -- falls back to the scalar loop
--
-- The choice of loop is made once per call, not per entity, and the vector
-- function is monomorphic, so GHC inlines it. Measured at the same cost as the
-- hand-written kernel; see the README's numbers.
cmapV
  :: forall dstC srcC.
     ( StorageOf dstC ~ SL.FloatArr dstC
     , StorageOf srcC ~ SL.FloatArr srcC
     )
  => LaneOp
  -> Store dstC -> Store srcC
  -> IO ()
cmapV op (Store dst) (Store src) = Lo.cmapV op dst src

-- | @cmap f dst src@ sets @dst[e] = f (src[e]) (dst[e])@ for every entity,
-- where @f@ is any function on the component.
--
-- This is the general path. It handles anything 'cmapV' cannot — an operator
-- with no vector instruction, a transform that mixes the two lanes, or an
-- order-dependent fold — and it is scalar, because no instruction applies an
-- arbitrary function to four floats at once.
--
-- The cost is real: about 1.35 ns\/float against 0.13 for 'cmapV'.
cmap
  :: forall dstC srcC.
     ( PackedFloat dstC, PackedFloat srcC
     , StorageOf dstC ~ SL.FloatArr dstC
     , StorageOf srcC ~ SL.FloatArr srcC
     )
  => (srcC -> dstC -> dstC)
  -> Store dstC -> Store srcC
  -> IO ()
{-# INLINE cmap #-}
cmap f (Store dst) (Store src) =
  let n = min (SL.floatArrCapacity dst) (SL.floatArrCapacity src)
  in go dst src f 0 n
 where
  go !d !s !g !i !n
    | i >= n = pure ()
    | otherwise = do
        sl <- SL.readFloatArr s i 0
        sr <- SL.readFloatArr s i 1
        dl <- SL.readFloatArr d i 0
        dr <- SL.readFloatArr d i 1
        let dstV = fromLanes dl dr :: dstC
            srcV = fromLanes sl sr :: srcC
            out = g srcV dstV
            (ol, or_) = toLanes out
        SL.writeFloatArr d i 0 ol
        SL.writeFloatArr d i 1 or_
        go d s g (i + 1) n

