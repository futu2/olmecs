{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Compile-time store lookup inside a world record.
--
-- This is what replaces apecs' @makeWorld@ Template Haskell. The strategy
-- (borrowed from @generic-lens@, and from the stalled apecs 1.0 branch) is:
--
-- 1. Each store type says which component it holds, via 'Components'.
-- 2. 'Stores' walks the world's 'Generic' representation and collects the
--    stores whose component matches the one asked for.
-- 3. 'Unique' turns "none" or "several" into a readable type error, and "one"
--    into the store type.
-- 4. 'GHasField' extracts that field at runtime; the compiler specialises the
--    whole chain, so it becomes a single record projection.
--
-- Nothing here survives into the generated loop: no dictionary, no runtime type
-- lookup, no per-query map.
module Dynamecs.Focus
  ( Components
  , GetStore
  , HasStore (..)
  , focusStore
  , GHasField (..)

    -- * Walking every store
  , EachStore (..)
  , StoreOps (..)
  , GEachStore (..)

    -- * Building a world
  , NewWorld (..)
  , GNewWorld (..)

    -- * The entity allocator
  , HasAlloc (..)
  ) where

import Data.Kind (Type)

import Dynamecs.Flat (FlatComp)
import GHC.Generics
import GHC.TypeLits

import Dynamecs.Entity (EntityAllocator, newEntityAllocator)
import Dynamecs.Store (SparseSet, delete, member, newSparseSet)

-- ---------------------------------------------------------------------------
-- Step 1: which component does a store provide?
-- ---------------------------------------------------------------------------

-- | The components a store provides. One per store, for now.
--
-- The allocator is a world field but not a store: it provides no component, so
-- 'Stores' finds nothing for any @c@ through it. That is what keeps a world with
-- both stores and an allocator from reporting "more than one store" for every
-- component -- the allocator is invisible to component lookup.
type family Components (s :: Type) :: [Type] where
  Components (SparseSet c) = '[c]
  Components EntityAllocator = '[]

-- ---------------------------------------------------------------------------
-- Step 2: find the store for a component inside a world representation
-- ---------------------------------------------------------------------------

-- | Does store @k@ provide component @c@? Yields @'[k]@ or @'[]@.
--
-- Every store provides exactly one component (see 'Components'), so this is a
-- membership test rather than a search: simpler than a general list search and
-- much easier for the type checker to reduce.
type family Provides (c :: Type) (k :: Type) :: [Type] where
  Provides c k = ProvidesIn c (Components k) k

type family ProvidesIn (c :: Type) (cs :: [Type]) (k :: Type) :: [Type] where
  ProvidesIn c '[] k = '[]
  ProvidesIn c (c ': cs) k = '[k]
  ProvidesIn c (q ': cs) k = ProvidesIn c cs k

-- | Turn 0 or many matches into a type error; exactly one into that type.
type family Unique (ts :: [t]) (none :: ErrorMessage) (many :: ErrorMessage) :: t where
  Unique '[c] none many = c
  Unique '[] none many = TypeError none
  Unique cs none many = TypeError many

-- | All the stores in a world representation that provide component @c@.
type family Stores (w :: Type -> Type) (c :: Type) :: [Type] where
  Stores (K1 q k) c = Provides c k
  Stores (M1 p q k) c = Stores k c
  Stores (l :*: r) c = Append (Stores l c) (Stores r c)

type family Append (l :: [Type]) (r :: [Type]) :: [Type] where
  Append (l ': ls) rs = l ': Append ls rs
  Append '[] rs = rs

-- | The store type for component @c@ in world @w@, with readable errors.
type GetStore w c =
  Unique
    (Stores (Rep w) c)
    ( 'Text "dynamecs: world type '"
        ':<>: 'ShowType w
        ':<>: 'Text "' has no store for component '"
        ':<>: 'ShowType c
        ':<>: 'Text "'"
    )
    ( 'Text "dynamecs: world type '"
        ':<>: 'ShowType w
        ':<>: 'Text "' has more than one store for component '"
        ':<>: 'ShowType c
        ':<>: 'Text "': "
        ':$$: 'ShowType (Stores (Rep w) c)
    )

-- ---------------------------------------------------------------------------
-- Step 3: extract the field at runtime
-- ---------------------------------------------------------------------------

-- | How often a store type occurs in a world representation. Guides which side
-- of a product to descend into, so that the runtime extraction is a straight
-- line rather than a search.
type family CountTypes (w :: Type -> Type) (s :: Type) :: Nat where
  CountTypes (K1 q s) s = 1
  CountTypes (K1 q w) s = 0
  CountTypes (M1 p q k) s = CountTypes k s
  CountTypes (l :*: r) s = CountTypes l s + CountTypes r s

class GHasField (w :: Type -> Type) (s :: Type) where
  gAskField :: w x -> s

instance (GHasField r s) => GHasField (M1 i m r) s where
  {-# INLINE gAskField #-}
  gAskField (M1 x) = gAskField @r @s x

instance GHasField (K1 i s) s where
  {-# INLINE gAskField #-}
  gAskField (K1 x) = x

instance
  ( GHasTypeProduct (CountTypes l s) (l :*: r) s
  )
  => GHasField (l :*: r) s
  where
  {-# INLINE gAskField #-}
  gAskField = gAskFieldProduct @(CountTypes l s)

class GHasTypeProduct (wl :: Nat) (w :: Type -> Type) (s :: Type) where
  gAskFieldProduct :: w x -> s

-- | The store lives in the left branch (and only there).
instance (GHasField l s) => GHasTypeProduct 1 (l :*: r) s where
  {-# INLINE gAskFieldProduct #-}
  gAskFieldProduct (l :*: _) = gAskField @l @s l

-- | Not in the left branch, so it must be in the right.
instance (GHasField r s) => GHasTypeProduct 0 (l :*: r) s where
  {-# INLINE gAskFieldProduct #-}
  gAskFieldProduct (_ :*: r) = gAskField @r @s r

-- ---------------------------------------------------------------------------
-- Step 4: the user-facing constraint
-- ---------------------------------------------------------------------------

-- | A world can produce a store for component @c@.
--
-- The store type is a /functional dependency/ of @(w, c)@ rather than an
-- associated type. This matters for type inference: with @GetStore w c@ as a
-- type family, GHC cannot reduce @Unique (Stores ...)@ until @w@ is known
-- concretely, so polymorphic combinators fail to typecheck. As a fundep the
-- store type is determined by instance resolution, which works at any
-- polymorphism depth -- and it disappears from the generated code just the same.
class HasStore w c s | w c -> s where
  storeOf :: w -> s

instance
  ( Generic w
  , s ~ GetStore w c
  , GHasField (Rep w) s
  )
  => HasStore w c s
  where
  {-# INLINE storeOf #-}
  storeOf = gAskField . from

-- | Convenience: get the store for @c@ out of an already-unwrapped world.
{-# INLINE focusStore #-}
focusStore :: forall w c s. (HasStore w c s) => w -> s
focusStore = storeOf @w @c @s

-- ---------------------------------------------------------------------------
-- The entity allocator, found the same way
-- ---------------------------------------------------------------------------

-- | A world can produce its entity allocator.
--
-- This is deliberately a separate class from 'HasStore' rather than a reuse of
-- it. 'HasStore' resolves through 'Components', which says what /component/ a
-- /store/ holds; the allocator is neither, and pretending otherwise would need a
-- fake @Components EntityAllocator@ entry. The lookup machinery is shared
-- ('GHasField'), only the user-facing constraint is specialised -- which also
-- gives a better error when a world forgets the field.
class HasAlloc w where
  allocOf :: w -> EntityAllocator

instance
  ( Generic w
  , GHasField (Rep w) EntityAllocator
  )
  => HasAlloc w
  where
  {-# INLINE allocOf #-}
  allocOf = gAskField . from

-- ---------------------------------------------------------------------------
-- Step 5: walk every store in a world
-- ---------------------------------------------------------------------------

-- | Run an action on every store in a world, whatever its component type.
--
-- The per-component operations in "Dynamecs.System" all name their component, so
-- an operation that must touch /all/ of them -- despawning an entity, cloning
-- one, serialising a world -- has no way to say "every store". This class is
-- that way to say it.
--
-- It is a plain 'GTraversable'-style walk over the world's 'Generic'
-- representation: metadata is transparent, a product walks both sides, and a
-- leaf hands the store to the callback. Because it is a class rather than a list
-- of store types, adding a component to the world record needs no change here.
-- | What can be done to a store without knowing its component type.
--
-- 'eachStore' below hands each field of a world to a callback, but the callback
-- is rank-2 (@forall x. x -> IO ()@) so it cannot assume anything about @x@ --
-- in particular it cannot require the @Unbox@ constraint that a store's
-- operations need. This class is that missing assumption, stated once for every
-- store type.
--
-- A store that cannot answer these has no business being in a world. The
-- allocator is the one field that is in a world but is /not/ a store: its
-- instance does nothing, which is exactly right for a walk that means "remove
-- this entity from everything that holds components". Making it a no-op here is
-- better than teaching the walker to skip fields, because it keeps the rule
-- ("every world field answers 'StoreOps'") uniform.
class StoreOps x where
  -- | Remove an entity from this store, if present.
  deleteFrom :: Int -> x -> IO ()
  -- | Does this store hold the entity?
  holds :: Int -> x -> IO Bool

instance (FlatComp c) => StoreOps (SparseSet c) where
  {-# INLINE deleteFrom #-}
  deleteFrom e ss = delete ss e
  {-# INLINE holds #-}
  holds e ss = member ss e

-- The allocator holds no components, so an entity is never in it.
instance StoreOps EntityAllocator where
  {-# INLINE deleteFrom #-}
  deleteFrom _ _ = pure ()
  {-# INLINE holds #-}
  holds _ _ = pure False

-- | Walk every store in a world.
class GEachStore (f :: Type -> Type) where
  gEachStore :: f p -> (forall x. StoreOps x => x -> IO ()) -> IO ()

instance (GEachStore f) => GEachStore (M1 D d f) where
  {-# INLINE gEachStore #-}
  gEachStore (M1 x) k = gEachStore x k

instance (GEachStore f) => GEachStore (M1 C c f) where
  {-# INLINE gEachStore #-}
  gEachStore (M1 x) k = gEachStore x k

instance (GEachStore f) => GEachStore (M1 S s f) where
  {-# INLINE gEachStore #-}
  gEachStore (M1 x) k = gEachStore x k

-- The leaf: a field is a store. This is where the callback fires.
instance (StoreOps x) => GEachStore (K1 i x) where
  {-# INLINE gEachStore #-}
  gEachStore (K1 x) k = k x

instance (GEachStore l, GEachStore r) => GEachStore (l :*: r) where
  {-# INLINE gEachStore #-}
  gEachStore (l :*: r) k = gEachStore l k >> gEachStore r k

instance GEachStore V1 where
  {-# INLINE gEachStore #-}
  gEachStore _ _ = pure ()

-- | A world whose stores can all be walked.
--
-- This is what 'Dynamecs.System.despawn' is built on; a user does not normally
-- need to write it.
class EachStore w where
  eachStore :: w -> (forall x. StoreOps x => x -> IO ()) -> IO ()

instance (Generic w, GEachStore (Rep w)) => EachStore w where
  {-# INLINE eachStore #-}
  eachStore w k = gEachStore (from w) k

-- ---------------------------------------------------------------------------
-- Building a world from its record type
-- ---------------------------------------------------------------------------

-- | Build every store in a world record.
--
-- The user writes the world as a record of stores and nothing else:
--
-- > data GameWorld = GameWorld
-- >   (SparseSet Position) (SparseSet Velocity) (SparseSet Health)
-- >   deriving (Generic)
-- >
-- > w <- newWorld 4096 512   -- no constructor application, no <$>/<*>, no arity
--
-- No @!@ on the fields, and none is wanted: every field is produced by an 'IO'
-- action here, so it is already evaluated to a constructor by the time it is
-- stored. A strictness annotation would restate that and nothing else. The
-- example used to carry eight of them, which is a large part of why the world
-- declaration looked noisier than it is.
--
-- The one case where laziness would matter is building a world by hand instead
-- of with 'newWorld' -- @GameWorld undefined undefined@ would defer the error
-- instead of failing at construction. 'newWorld' is the intended path, and it
-- does not have that hole.
--
-- Adding a component to the world means adding one field and nothing else --
-- previously it also meant threading one more @<*> newSparseSet cap hint@ in the
-- right position, which is both noisy and easy to get wrong silently.
class GNewWorld (f :: Type -> Type) where
  gNewWorld :: Int -> Int -> IO (f p)

instance (GNewWorld f) => GNewWorld (M1 D d f) where
  {-# INLINE gNewWorld #-}
  gNewWorld c h = M1 <$> gNewWorld c h

instance (GNewWorld f) => GNewWorld (M1 C c f) where
  {-# INLINE gNewWorld #-}
  gNewWorld cap h = M1 <$> gNewWorld cap h

instance (GNewWorld l, GNewWorld r) => GNewWorld (l :*: r) where
  {-# INLINE gNewWorld #-}
  gNewWorld cap h = (:*:) <$> gNewWorld cap h <*> gNewWorld cap h

-- The leaf: a store. Its component type is what tells 'newSparseSet' how wide an
-- element is, and it comes straight out of the field's type -- which is why this
-- instance is written for @SparseSet c@ and not for an opaque field.
instance (FlatComp c) => GNewWorld (M1 S s (K1 i (SparseSet c))) where
  {-# INLINE gNewWorld #-}
  gNewWorld cap h = M1 . K1 <$> newSparseSet cap h

-- The other leaf: the entity allocator.
--
-- Putting the allocator in the world record is what lets @spawn@ and 'despawn'
-- reach it without a parameter: the same type-directed lookup that finds a
-- component store finds this field. It is a leaf of its own so that a world can
-- contain exactly one, and so that 'newWorld' allocates it rather than asking
-- the caller to.
instance GNewWorld (M1 S s (K1 i EntityAllocator)) where
  {-# INLINE gNewWorld #-}
  gNewWorld cap _h = M1 . K1 <$> newEntityAllocator cap

-- | A world record whose stores can all be allocated.
class NewWorld w where
  -- | @newWorld capacity hint@ builds every store in @w@.
  --
  -- @capacity@ is the entity id space each store's sparse array must cover;
  -- @hint@ pre-sizes the dense arrays.
  newWorld :: Int -> Int -> IO w

instance (Generic w, GNewWorld (Rep w)) => NewWorld w where
  {-# INLINE newWorld #-}
  newWorld cap h = to <$> gNewWorld @(Rep w) cap h
