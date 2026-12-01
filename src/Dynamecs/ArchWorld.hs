{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Archetype worlds.
--
-- An archetype here is an ordinary record of aligned 'Dynamecs.Arch.Arch'
-- arrays:
--
-- > data Unit = Unit (Arch Position) (Arch Velocity)   -- entities with both
-- > data Static = Static (Arch Position)               -- Position only
-- > data World = World Unit Static
--
-- All arrays inside one archetype agree on their entry order, so a query that
-- matches a single archetype is a straight aligned loop with no index
-- translation. On the real 2 x @f32@ @pos_vel@ workload that is ~1.0 ns/visited
-- against the sparse set's ~1.7-1.9; the difference is the sparse probe's
-- dependent load, not anything in the query combinators.
--
-- The programmer names the archetypes rather than the library inferring them
-- from a runtime component-set key. Varying the archetype set at runtime would
-- require a dynamic lookup plus a cast inside the loop, which is exactly the
-- cost this design exists to avoid.
module Dynamecs.ArchWorld
  ( -- * Archetype components
    HasArch (..)

    -- * Queries
  , eachJoinArch
  , eachArch
  , mapArch

    -- * Entity lifecycle
  , spawnIn
  , spawnIn2
  , despawnIn
  , removeFrom
  , removeFrom2
  ) where

import Data.Kind (Type)
import GHC.Generics
import GHC.TypeLits
import qualified Data.Vector.Unboxed.Mutable as UM

import Dynamecs.Arch
import Dynamecs.Entity

-- | Archetype record @a@ holds a component of type @c@.
--
-- This is what lets a plain record be an archetype:
--
-- > data Unit = Unit (Arch Position) (Arch Velocity)
-- > deriving instance Generic Unit
--
-- The field is chosen at compile time by walking @Rep a@, so 'archOf' compiles
-- to a single record projection.
class HasArch a c where
  archOf :: a -> Arch c

instance (Generic a, GHolds (Rep a) c) => HasArch a c where
  {-# INLINE archOf #-}
  archOf = gArchOf . from

-- | Find the 'Arch' whose component is @c@ inside a generic representation.
class GHolds (f :: Type -> Type) (c :: Type) where
  gArchOf :: f x -> Arch c

instance (GHolds f c) => GHolds (M1 i m f) c where
  {-# INLINE gArchOf #-}
  gArchOf (M1 x) = gArchOf @f @c x

instance GHolds (K1 i (Arch c)) c where
  {-# INLINE gArchOf #-}
  gArchOf (K1 x) = x

instance
  ( PickArch' (CountArch c l) (l :*: r) c
  )
  => GHolds (l :*: r) c
  where
  {-# INLINE gArchOf #-}
  gArchOf = pickArch @(CountArch c l)

-- | How many fields of this product hold component @c@ (0 or 1 for a
-- well-formed archetype).
type family CountArch (c :: Type) (f :: Type -> Type) :: Nat where
  CountArch c (K1 i (Arch c)) = 1
  CountArch c (K1 i x) = 0
  CountArch c (M1 i m f) = CountArch c f
  CountArch c (l :*: r) = CountArch c l + CountArch c r

class PickArch' (n :: Nat) (f :: Type -> Type) (c :: Type) where
  pickArch :: f x -> Arch c

instance (GHolds l c) => PickArch' 1 (l :*: r) c where
  {-# INLINE pickArch #-}
  pickArch (l :*: _) = gArchOf @l @c l

instance
  ( CountArch c l ~ 0
  , GHolds r c
  )
  => PickArch' 0 (l :*: r) c
  where
  {-# INLINE pickArch #-}
  pickArch (_ :*: r) = gArchOf @r @c r

-- | Aligned two-component update inside one archetype.
--
-- Both components must live in the same archetype, i.e. their arrays must have
-- the same entry order. That is the invariant 'spawnIn2' maintains.
{-# INLINE eachJoinArch #-}
eachJoinArch :: forall a c d. (UM.Unbox c, UM.Unbox d, HasArch a c, HasArch a d) => a -> (c -> d -> d) -> IO ()
eachJoinArch a f = forEachPair (archOf @a @c a) (archOf @a @d a) f

-- | Update every component of type @c@ in one archetype.
{-# INLINE eachArch #-}
eachArch :: forall a c. (UM.Unbox c, HasArch a c) => a -> (Int -> c -> IO ()) -> IO ()
eachArch a = forEachWithEntity (archOf @a @c a)

-- | In-place update of one archetype's components.
{-# INLINE mapArch #-}
mapArch :: forall a c. (UM.Unbox c, HasArch a c) => a -> (c -> c) -> IO ()
mapArch a = mapInPlace (archOf @a @c a)

-- | Insert an entity into an archetype.
{-# INLINE spawnIn #-}
spawnIn :: forall a c. (UM.Unbox c, HasArch a c) => EntityAllocator -> a -> c -> IO Entity
spawnIn alloc a c = do
  e <- allocEntity alloc
  push (archOf @a @c a) (unEntity e) c
  pure e

-- | Insert an entity with two components belonging to the same archetype.
--
-- Both pushes happen in lockstep, so the two arrays stay index-aligned.
{-# INLINE spawnIn2 #-}
spawnIn2 :: forall a c d. (UM.Unbox c, UM.Unbox d, HasArch a c, HasArch a d) => EntityAllocator -> a -> c -> d -> IO Entity
spawnIn2 alloc a c d = do
  e <- allocEntity alloc
  let eid = unEntity e
  push (archOf @a @c a) eid c
  push (archOf @a @d a) eid d
  pure e

-- | Remove an entity from an archetype. Safe if it is not present.
{-# INLINE despawnIn #-}
despawnIn :: forall a c. (UM.Unbox c, HasArch a c) => EntityAllocator -> a -> Entity -> IO ()
despawnIn alloc a (Entity e) = do
  let ar :: Arch c
      ar = archOf @a @c a
  i <- findEntity ar e
  if i < 0
    then pure ()
    else do
      _ <- swapRemoveAt ar i
      freeEntity alloc (Entity e)

-- | Remove an entity from a two-component archetype, keeping both arrays
-- aligned. Use this rather than 'removeFrom' on a multi-component archetype.
{-# INLINE removeFrom2 #-}
removeFrom2 :: forall a c d. (UM.Unbox c, UM.Unbox d, HasArch a c, HasArch a d) => a -> Entity -> IO ()
removeFrom2 a (Entity e) = do
  let arC :: Arch c
      arC = archOf @a @c a
      arD :: Arch d
      arD = archOf @a @d a
  i <- findEntity arC e
  if i < 0 then pure () else swapRemovePair arC arD i

-- | Remove an entity from a /single-component/ archetype without freeing the id.
--
-- On a multi-component archetype this leaves the other arrays misaligned; use
-- 'removeFrom2'.
{-# INLINE removeFrom #-}
removeFrom :: forall a c. (UM.Unbox c, HasArch a c) => a -> Entity -> IO ()
removeFrom a (Entity e) = do
  let ar :: Arch c
      ar = archOf @a @c a
  i <- findEntity ar e
  if i < 0 then pure () else do
    _ <- swapRemoveAt ar i
    pure ()
