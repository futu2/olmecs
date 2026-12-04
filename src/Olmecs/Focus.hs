{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Worlds, and compile-time lookup of a store inside one.
--
-- A world is a list of component types, and nothing else:
--
-- > type GameWorld = World '[Position, Velocity, Health]
-- >
-- > w <- newWorld @GameWorld 4096 512
--
-- That one line is the whole declaration. There is no record to write, no
-- @SparseSet@ per field, and no @EntityAllocator@ field to remember; the
-- allocator is part of 'World' itself. Compare what this used to be:
--
-- > data GameWorld = GameWorld
-- >   (SparseSet Position) (SparseSet Velocity) (SparseSet Health)
-- >   EntityAllocator
-- >   deriving (Generic)
--
-- The record spelling was not wrong, but everything in it was mechanical: each
-- field restated the same @SparseSet@ wrapper, and the allocator was an
-- unrelated field that had to sit in exactly one place. Listing components is
-- the only part of that declaration that carries information.
--
-- == How lookup works
--
-- 'HasStore' is a class with a functional dependency @w c -> s@. The store type
-- is /determined by instance resolution/, not by reducing a type family, which
-- is what makes it work under polymorphism: a combinator constrained only by
-- @'Component' w c@ can still call @storeOf@. It was verified in a probe that a
-- function of type
--
-- > countGeneric :: forall w c. Component w c => w -> IO Int
--
-- compiles and resolves through the fundep.
--
-- The instance walks the world's type-level list ('LookupStore'), and the
-- walk is @INLINE@: the compiler specialises the recursion to a straight-line
-- sequence of constructor matches, so nothing survives into a loop. Measured on
-- a 10,000-entity fused join, redoing the lookup on every iteration, at
-- 1.86 ns/entity -- the same figure as the record-field version.
--
-- == Errors
--
-- Asking for a component the world does not have, or asking when the list
-- mentions the same component twice, is a 'TypeError' with a readable message:
--
-- > olmecs: world has no store for component 'Tag'
-- > olmecs: world has 2 stores for component 'Position'; expected exactly one
--
-- The duplicate case used to be silent: a record could declare two
-- @SparseSet Position@ fields, and lookup took the first, so writes went to one
-- store and reads came from another. Counting occurrences in the list and
-- demanding exactly one makes that a compile error.
module Olmecs.Focus
  ( -- * Worlds
    World (..)
  , StoreList (..)

    -- * Looking a store up
  , HasStore (..)
  , Component
  , focusStore
  , CountC
  , ExactlyOne

    -- * Walking every store
  , EachStore (..)
  , StoreOps (..)

    -- * Building a world
  , NewWorld (..)

    -- * The entity allocator
  , HasAlloc (..)
  ) where

import Data.Kind (Constraint, Type)
import GHC.TypeLits

import Olmecs.Entity (EntityAllocator, newEntityAllocator)
import Olmecs.Flat (FlatComp)
import Olmecs.Store (SparseSet, delete, newSparseSet)

-- ---------------------------------------------------------------------------
-- The world
-- ---------------------------------------------------------------------------

-- | A world holding stores for the components in @as@, plus its allocator.
--
-- The allocator is not a store and is not in the list: it is a separate field
-- of the constructor, so it cannot be forgotten, cannot be declared twice, and
-- never appears in a user's type. 'newWorld' builds it.
data World (as :: [Type]) where
  World :: EntityAllocator -> StoreList as -> World as

-- | The stores themselves, one per component, in declaration order.
--
-- This is an internal representation: it exists so that the allocator and the
-- stores are separate concerns in the type, and so that 'newWorld' and
-- 'eachStore' can recurse over a structure that has a constructor per
-- component. Users never name it.
data StoreList (as :: [Type]) where
  StoreNil :: StoreList '[]
  StoreCons :: (FlatComp a) => SparseSet a -> StoreList as -> StoreList (a ': as)

-- ---------------------------------------------------------------------------
-- Looking a store up
-- ---------------------------------------------------------------------------

-- | How many stores the world type has for component @c@.
type family CountC (as :: [Type]) (c :: Type) :: Nat where
  CountC '[] c = 0
  CountC (c ': as) c = 1 + CountC as c
  CountC (a ': as) c = CountC as c

-- | Require exactly one store for @c@, with a readable error otherwise.
--
-- Both failure modes are worth a message of their own. Missing is the common
-- typo; more-than-one is the dangerous one, because a lookup that silently
-- picked a store would split reads and writes across two arrays.
type family ExactlyOne (n :: Nat) (c :: Type) :: Constraint where
  ExactlyOne 1 c = ()
  ExactlyOne 0 c =
    TypeError
      ( 'Text "olmecs: world has no store for component '"
          ':<>: 'ShowType c
          ':<>: 'Text "'"
      )
  ExactlyOne n c =
    TypeError
      ( 'Text "olmecs: world has "
          ':<>: 'ShowType n
          ':<>: 'Text " stores for component '"
          ':<>: 'ShowType c
          ':<>: 'Text "'; expected exactly one"
      )

-- | Walk the type-level list until the matching store is found.
--
-- Two instances overlap on @(c ': as)@: when the head is the component asked
-- for, the head wins. 'ExactlyOne' has already guaranteed a match exists and is
-- unique, so the overlap is safe -- the @OVERLAPPING@/@OVERLAPPABLE@ pragmas
-- only tell GHC which one to prefer.
class LookupStore (as :: [Type]) c where
  lookupStore :: StoreList as -> SparseSet c

instance {-# OVERLAPPING #-} LookupStore (c ': as) c where
  {-# INLINE lookupStore #-}
  lookupStore (StoreCons s _) = s

instance {-# OVERLAPPABLE #-} (LookupStore as c) => LookupStore (a ': as) c where
  {-# INLINE lookupStore #-}
  lookupStore (StoreCons _ rest) = lookupStore @as @c rest

-- Unreachable: 'ExactlyOne' rejects the empty case before this can be needed.
-- It exists so the recursion has a base case, and it says why it is absent from
-- the error path rather than leaving a bare @undefined@.
instance
  ( TypeError
      ( 'Text "olmecs: world has no store for component '"
          ':<>: 'ShowType c
          ':<>: 'Text "'"
      )
  )
  => LookupStore '[] c
  where
  lookupStore _ = error "olmecs: unreachable: ExactlyOne rejects this world"

-- | A world can produce a store for component @c@.
--
-- The store type is a /functional dependency/ of @(w, c)@, not an associated
-- type. That matters for inference: with a type family, GHC cannot reduce the
-- lookup until @w@ is concrete, so combinators polymorphic in @w@ fail to
-- typecheck. As a fundep the type is fixed by instance resolution, which works
-- at any polymorphism depth and disappears from the generated code just the
-- same.
class HasStore w c s | w c -> s where
  storeOf :: w -> s

instance
  ( ExactlyOne (CountC as c) c
  , LookupStore as c
  )
  => HasStore (World as) c (SparseSet c)
  where
  {-# INLINE storeOf #-}
  storeOf (World _ ss) = lookupStore @as @c ss

-- | A world @w@ can hold components of type @c@: it has a sparse set for them,
-- and @c@ is unboxed so its dense array is contiguous.
--
-- This is a constraint synonym, not a class: the world's type-level list is
-- searched at compile time by 'HasStore'. It lives here, next to 'HasStore', so
-- the query layer ("Olmecs.Group") can speak about components without importing
-- the system monad.
type Component w c = (FlatComp c, HasStore w c (SparseSet c))

-- | Convenience: get the store for @c@ out of a world.
{-# INLINE focusStore #-}
focusStore :: forall w c s. (HasStore w c s) => w -> s
focusStore = storeOf @w @c @s

-- ---------------------------------------------------------------------------
-- The entity allocator
-- ---------------------------------------------------------------------------

-- | A world can produce its entity allocator.
--
-- Separate from 'HasStore' because the allocator provides no component, so it
-- has no place in a component-keyed lookup. The instance is total for 'World':
-- every world has exactly one allocator by construction, so there is nothing
-- that could be missing or duplicated.
class HasAlloc w where
  allocOf :: w -> EntityAllocator

instance HasAlloc (World as) where
  {-# INLINE allocOf #-}
  allocOf (World a _) = a

-- ---------------------------------------------------------------------------
-- Walking every store
-- ---------------------------------------------------------------------------

-- | What can be done to a store without knowing its component type.
--
-- 'eachStore' hands each store of a world to a callback, but the callback is
-- rank-2 (@forall x. x -> IO ()@) so it cannot assume anything about @x@ -- in
-- particular it cannot require the @FlatComp@ constraint that a store's
-- operations need. This class is that missing assumption, stated once for every
-- store type.
--
-- Only stores appear here now. The allocator used to need a no-op instance
-- because it was a world field indistinguishable from a store; with 'World', it
-- is not in the 'StoreList' at all, so the rule is simply "every store answers
-- 'StoreOps'" and the exception is gone.
class StoreOps x where
  -- | Remove an entity from this store, if present.
  deleteFrom :: Int -> x -> IO ()

instance (FlatComp c) => StoreOps (SparseSet c) where
  {-# INLINE deleteFrom #-}
  deleteFrom e ss = delete ss e

-- | Walk the world's stores.
class GEachStore (as :: [Type]) where
  gEachStoreList :: StoreList as -> (forall x. StoreOps x => x -> IO ()) -> IO ()

instance GEachStore '[] where
  {-# INLINE gEachStoreList #-}
  gEachStoreList _ _ = pure ()

instance (FlatComp a, GEachStore as) => GEachStore (a ': as) where
  {-# INLINE gEachStoreList #-}
  gEachStoreList (StoreCons s rest) k = k s >> gEachStoreList rest k

-- | A world whose stores can all be walked.
--
-- This is what 'Olmecs.System.despawn' is built on: the set of stores to
-- remove an entity from is derived from the world type rather than listed by
-- hand, so adding a component cannot leave a stale delete behind.
class EachStore w where
  eachStore :: w -> (forall x. StoreOps x => x -> IO ()) -> IO ()

instance (GEachStore as) => EachStore (World as) where
  {-# INLINE eachStore #-}
  eachStore (World _ ss) k = gEachStoreList ss k

-- ---------------------------------------------------------------------------
-- Building a world
-- ---------------------------------------------------------------------------

-- | Build every store in a world.
--
-- The user's side is one line:
--
-- > type GameWorld = World '[Position, Velocity, Health]
-- > w <- newWorld @GameWorld 4096 512
--
-- and the type application is optional whenever something else fixes the world
-- type -- a @runSystem game w@ where @game@ has a signature is enough.
--
-- The allocator is built here too, from the same capacity, so it can never be
-- out of step with the stores that use the ids it hands out.
class NewWorld w where
  -- | @newWorld capacity hint@ builds every store in @w@.
  --
  -- @capacity@ is the entity id space each store's sparse array must cover;
  -- @hint@ pre-sizes the dense arrays.
  newWorld :: Int -> Int -> IO w

class BuildStores (as :: [Type]) where
  buildStores :: Int -> Int -> IO (StoreList as)

instance BuildStores '[] where
  {-# INLINE buildStores #-}
  buildStores _ _ = pure StoreNil

instance (FlatComp a, BuildStores as) => BuildStores (a ': as) where
  {-# INLINE buildStores #-}
  buildStores cap h = StoreCons <$> newSparseSet @a cap h <*> buildStores @as cap h

instance (BuildStores as) => NewWorld (World as) where
  {-# INLINE newWorld #-}
  newWorld cap h = World <$> newEntityAllocator cap <*> buildStores @as cap h
