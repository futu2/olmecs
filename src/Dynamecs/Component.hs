{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | One store type for every component.
--
-- == What this module is now
--
-- It used to be a dispatch layer: a type family chose between a packed SIMD array
-- and a sparse set based on the component's 'Generic' shape, so @Store P2@ and
-- @Store P8@ had different representations behind one name. That layer existed
-- because a sparse set needed @Unbox@ while the SIMD array did not, and the two
-- could not be unified.
--
-- They are unified now. 'SparseSet' stores components in a flat byte array laid
-- out from 'Generic', which is the same layout the SIMD array wanted -- so there
-- is exactly one representation, and this module is a thin, honest wrapper:
--
-- > newtype Store c = Store (SparseSet c)
--
-- The type family, the lane-count deduction, the @IsPairFloat@ compatibility
-- shims and the @StorageOf@ split are all gone. Nothing chooses a storage any
-- more, because there is nothing to choose.
--
-- == What survived, and why
--
-- The lane-addressed interface (@readStore p i 0@) survives because it is the
-- public face of a component in "Dynamecs.Reactive" and in user code, and
-- because a component's bytes /are/ its float lanes. It is now implemented with
-- 'Dynamecs.Flat.readFlatLane', so a lane read is one offset into the flat array
-- rather than a second storage's accessor.
--
-- @cmapV@ survives and is now honest about what it does: it walks the dense
-- arrays of /one/ store pairing elements by dense index. That is correct when
-- both sides are the same store, and 'cmapV' refuses to pretend otherwise --
-- see its documentation for why a two-store @addps@ is not available here and
-- what to use instead.
module Dynamecs.Component
  ( -- * Stores
    Store (..)

    -- * Construction
  , newStore
  , storeCapacity
  , storeLanes
  , storeSize
  , StoreLanes

    -- * Single-entity access
  , readStore
  , writeStore
  , fillStore

    -- * Element access
  , readComp
  , writeComp
  , readCompAt
  , writeCompAt

    -- * Transforms
  , cmapV
  , addStore
  , LaneOp
  , laneAdd
  , laneSub
  , laneMul
  , laneDiv
  , laneMax
  , laneMin
  , laneOther

    -- * Re-exports for callers that used the old names
  , S.SparseSet
  ) where

import qualified Data.Vector.Unboxed.Mutable as UM
import Data.IORef (readIORef)

import Data.Kind (Type)
import GHC.Generics
import GHC.TypeNats (Nat, type (+))

import Dynamecs.Flat
import Dynamecs.Lane (LaneOp, laneAdd, laneDiv, laneMax, laneMin, laneMul,
                      laneOther, laneSub)
import qualified Dynamecs.Lane as Lo
import qualified Dynamecs.Store as S

-- | The user-facing store. Exactly one representation.
newtype Store c = Store (S.SparseSet c)

-- ---------------------------------------------------------------------------
-- Construction
-- ---------------------------------------------------------------------------
--
-- | Allocate a store with @n@ entities already present.
--
-- The entities are ids @0 .. n-1@, so a caller can read or write index @i@
-- immediately -- which is what the old packed-array @newStore@ did, and what
-- every existing caller assumes. The difference is that these are real
-- sparse-set entries rather than positions in an array, so lane access and
-- whole-component access address the same thing.
--
-- The components start zeroed, matching a freshly zero-filled packed array.
newStore :: forall c. (FlatComp c) => Int -> IO (Store c)
newStore n = do
  ss <- S.newSparseSet (max n 1) (max n 1)
  S.preallocate ss n
  pure (Store ss)

-- | Capacity in entities.
storeCapacity :: forall c. (FlatComp c) => Store c -> IO Int
storeCapacity (Store ss) = do
  (sp, _, _, _, _) <- S.arrays ss
  _ <- pure sp
  UM.length <$> pure sp

-- | Live component count.
storeSize :: forall c. (FlatComp c) => Store c -> IO Int
storeSize (Store ss) = S.size ss

-- | Float lanes per component. 2 for a two-float component, 0 for a component
-- whose fields are not all floats.
storeLanes :: forall c. (FlatComp c, FloatOnly c) => Store c -> Int
storeLanes (Store ss) = S.storeLaneCount ss

-- ---------------------------------------------------------------------------
-- Single-entity access
-- ---------------------------------------------------------------------------

-- | Read lane @l@ of entity @i@.
readStore :: forall c. (FlatComp c, FloatOnly c) => Store c -> Int -> Int -> IO Float
readStore (Store ss) i l = S.readStoreLane ss i l

-- | Write lane @l@ of entity @i@.
writeStore :: forall c. (FlatComp c, FloatOnly c) => Store c -> Int -> Int -> Float -> IO ()
writeStore (Store ss) i l x = S.writeStoreLane ss i l x

-- | Fill every lane of every live component with a constant.
fillStore :: forall c. (FlatComp c, FloatOnly c) => Store c -> Float -> IO ()
fillStore (Store ss) x = S.fillAllLanes ss x

-- ---------------------------------------------------------------------------
-- Element access
-- ---------------------------------------------------------------------------

-- | Read a whole component by entity id.
readComp :: forall c. (FlatComp c) => Store c -> Int -> IO c
readComp (Store ss) = S.getComponent ss

-- | Write a whole component by entity id.
writeComp :: forall c. (FlatComp c) => Store c -> Int -> c -> IO ()
writeComp (Store ss) = S.insert ss

-- | Read the component at dense index @i@, ignoring entity identity.
readCompAt :: forall c. (FlatComp c) => Store c -> Int -> IO c
readCompAt (Store ss) i = S.readDense ss i

-- | Write the component at dense index @i@.
writeCompAt :: forall c. (FlatComp c) => Store c -> Int -> c -> IO ()
writeCompAt (Store ss) i = S.writeDense ss i

-- ---------------------------------------------------------------------------
-- Transforms
-- ---------------------------------------------------------------------------

-- | @cmapV op dst src@ applies a named operator lane-wise between two stores,
-- pairing elements by entity.
--
-- __Why this is not a bare @addps@ loop, and what it costs.__ The old version
-- could be, because its arrays had no entity identity: index @i@ meant the same
-- entity on both sides. A sparse set does not guarantee that -- the dense order
-- depends on insertion history, and two stores that received entities in a
-- different order have the same entity at different dense indices. Running
-- @addps@ straight across the two arrays would then add position 5 to velocity 3.
--
-- So this resolves each entity's slot before touching a lane, and it walks lanes
-- one at a time. Measured on 10 000 two-float entities, pinned:
--
-- | path | ns/entity |
-- |---|---|
-- | 'addStore', same dense order | **0.25** |
-- | 'cmapV', paired by entity | **3.3** |
--
-- That is a factor of 13. It used to be 160: two costs were not structural but
-- an accident of how the loop was written, and both are gone now.
--
--   * @cmapV@ had no @INLINE@ pragma, so a call from another module could not
--     inline 'Dynamecs.Lane.cmapVStore' and the whole loop was compiled without
--     knowing the operator or the component width. Adding it: 14.0 -> 6.2
--     ns/entity in this package's own benchmark.
--   * the loop read the source entity array and the destination sparse array
--     through 'Dynamecs.Store.entityAt' / 'Dynamecs.Store.slotOf', each of which
--     does its own 'readIORef'. Reading both once before the loop: 6.2 -> 3.3.
--
-- What is left is structural: matching by entity forbids the four-adjacent-floats
-- assumption @addps@ rests on, so every lane goes through its own indexed read
-- and write. Do not expect it to disappear without a shared-order token.
--
-- The two components must have the same flat width, stated by 'SameWidth'. That
-- is not a convenience: the loop walks the lanes of the destination and reads the
-- matching lane of the source, so a narrower source would silently drop lanes and
-- a wider one would read past the component. It used to compile and give wrong
-- numbers silently. Now it is a type error.
--
-- __Still reach for 'addStore' when the two stores share a dense order__ -- filled
-- together, neither had a deletion -- which is the normal case for a system that
-- runs before anything dies. 'cmapV' is for when they genuinely do not.
{-# INLINE cmapV #-}
cmapV
  :: forall d s. (SameWidth d s, FloatOnly d, FloatOnly s)
  => LaneOp -> Store d -> Store s -> IO ()
cmapV op (Store d) (Store s) = Lo.cmapVStore op d s

-- | @addStore dst src@ adds two stores element-wise, by dense index.
--
-- This is the vectorised join, and it is the one to reach for when both sides
-- share a dense order -- which is the normal case for two stores that were
-- filled together and never had a deletion. It is several times faster than
-- 'cmapV' because it does not resolve an entity slot per element.
--
-- It is exposed here rather than only in "Dynamecs.Flat" because a caller with
-- two @Store@s should not have to unwrap them to get the fast path.
{-# INLINE addStore #-}
addStore
  :: forall d s. (FlatComp d, FlatComp s, FloatOnly d, FloatOnly s, SameWidth d s)
  => Store d -> Store s -> IO ()
addStore (Store d) (Store s) = S.addDense d s

-- | Floats per component, as a type-level 'Nat'.
--
-- This is the width the vector code steps by, so a wrong value is a memory bug
-- rather than a wrong number -- which is why it stays expressible as a type
-- equality that a test can pin, even though the storage no longer differs by
-- width.
type family StoreLanes (c :: Type) :: Nat where
  StoreLanes c = RepLanes (Rep c)

type family RepLanes (f :: Type -> Type) :: Nat where
  RepLanes (M1 D d f) = RepLanes f
  RepLanes (M1 C c f) = RepLanes f
  RepLanes (l :*: r) = RepLanes l + RepLanes r
  RepLanes (S1 s (Rec0 Float)) = 1
  RepLanes (S1 s (Rec0 Double)) = 2
  RepLanes (S1 s (Rec0 Int)) = 2
  RepLanes (S1 s (Rec0 Word)) = 2
  RepLanes (S1 s (Rec0 Bool)) = 2
  RepLanes f = 1
