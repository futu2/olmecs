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
  ) where

import Data.Kind (Type)
import GHC.Generics
import GHC.TypeLits

import Dynamecs.Store (SparseSet)

-- ---------------------------------------------------------------------------
-- Step 1: which component does a store provide?
-- ---------------------------------------------------------------------------

-- | The components a store provides. One per store, for now.
type family Components (s :: Type) :: [Type] where
  Components (SparseSet c) = '[c]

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
