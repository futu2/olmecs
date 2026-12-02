{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The world and its query combinators.
--
-- A world is a plain record of sparse sets:
--
-- > data W = W (SparseSet Position) (SparseSet Velocity)
-- >   deriving (Generic)
--
-- No Template Haskell, no @Component@ class, no @Storage@ type family: the
-- component type is the store's element type, and 'Dynamecs.Focus' finds the
-- field by type at compile time.
--
-- The system combinators are written in terms of the store's fused loops
-- ('Dynamecs.Store.forEach', 'Dynamecs.Store.mapInPlace') rather than a
-- per-entity class method. That is deliberate: a per-entity dictionary dispatch
-- inside the loop cost 2.3x in a comparable design, and fusing removes it.
module Dynamecs.System
  ( System

    -- * The component constraint
    -- | @'Component' w c@ is the constraint every generic system needs: the
    -- world has a @SparseSet c@, and @c@ is unboxed so its dense array is
    -- contiguous. Exported because a user writing their own combinator on top
    -- of 'eachJoin' or 'eachInPlace' has to name it in the signature; without
    -- it the only way to write such a function is to repeat both halves by
    -- hand and hope the 'HasStore' fundep resolves.
  , Component

    -- * Running
  , runSystem

    -- * Queries
  , each
  , eachWith
  , eachInPlace
  , eachJoin
  , forMember
  , forEachWithStore

    -- * Single-entity operations
  , spawnWith
  , spawnWith2
  , insertC
  , deleteC
  , getC
  , setC

    -- * Counts
  , count

    -- * Access to the world
  , askWorld
  , withStore

    -- * Entities
  , Entity (..)
  , EntityAllocator
  , newEntityAllocator
  ) where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Reader
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

import Dynamecs.Entity
import Dynamecs.Focus
import Dynamecs.Store

-- | Systems are @ReaderT world IO@: the world is read-only during a system,
-- and stores carry their own mutation (they are mutable arrays behind 'IO').
type System w a = ReaderT w IO a

-- | A world @w@ can hold components of type @c@: it has a sparse set for them,
-- and @c@ is unboxed so the dense array is contiguous.
type Component w c = (UM.Unbox c, HasStore w c (SparseSet c))

-- | Run a system against a world.
{-# INLINE runSystem #-}
runSystem :: System w a -> w -> IO a
runSystem sys w = runReaderT sys w

-- | The current world.
{-# INLINE askWorld #-}
askWorld :: System w w
askWorld = ask

-- | Get a store for a component.
{-# INLINE withStore #-}
withStore :: forall w c. (Component w c) => System w (SparseSet c)
withStore = do
  w <- ask
  pure (storeOf @w @c w)

-- | Iterate every entity that has component @c@, with its component.
{-# INLINE each #-}
each
  :: forall w c
   . (Component w c)
  => (Entity -> c -> System w ())
  -> System w ()
each f = do
  w <- ask
  let ss = storeOf @w @c w
  liftIO $ forEach ss (\e c -> runReaderT (f (Entity e) c) w)

-- | Iterate every entity with component @c@, ignoring the entity.
{-# INLINE eachWith #-}
eachWith
  :: forall w c
   . (Component w c)
  => (c -> System w ())
  -> System w ()
eachWith f = each (\_ c -> f c)

-- | Fused in-place update of every component of type @c@. This is the fast
-- path: one linear walk over the dense array, no entity list materialised.
{-# INLINE eachInPlace #-}
eachInPlace :: forall w c. (Component w c) => (c -> c) -> System w ()
eachInPlace f = do
  w <- ask
  let ss = storeOf @w @c w
  liftIO $ mapInPlace ss f

-- | A fused two-component system: walk every entity with component @a@, and
-- read-modify-write its component @b@.
--
-- This is the primitive for \"position += velocity\": both stores' arrays are
-- read once, outside the loop, and the per-element cost is one sparse load plus
-- one dense access. Use this rather than 'each' when the body is a pure update,
-- because the fused form costs about a third of the non-fused one.
{-# INLINE eachJoin #-}
eachJoin
  :: forall w a b
   . (Component w a, Component w b)
  => (a -> b -> b)
  -> System w ()
eachJoin f = do
  w <- ask
  liftIO $ forEachJoin
    (storeOf @w @a @(SparseSet a) w)
    (storeOf @w @b @(SparseSet b) w)
    f

-- | Run an action for a specific entity if it has the component.
{-# INLINE forMember #-}
forMember
  :: forall w c
   . (Component w c)
  => Entity
  -> (c -> System w ())
  -> System w ()
forMember (Entity e) f = do
  w <- ask
  let ss = storeOf @w @c w
  ok <- liftIO (member ss e)
  when ok $ do
    c <- liftIO (getComponent ss e)
    f c
  where
    when b act = if b then act else pure ()

-- | Direct access to a store's fused loop, for when the combinators above do
-- not express what you need.
{-# INLINE forEachWithStore #-}
forEachWithStore
  :: forall w c
   . (Component w c)
  => (SparseSet c -> IO ())
  -> System w ()
forEachWithStore f = do
  w <- ask
  liftIO (f (storeOf @w @c w))

-- ---------------------------------------------------------------------------
-- Single-entity operations
-- ---------------------------------------------------------------------------

-- | Allocate an entity and insert one component.
{-# INLINE spawnWith #-}
spawnWith
  :: forall w c
   . (Component w c)
  => EntityAllocator
  -> c
  -> System w Entity
spawnWith alloc c = do
  w <- ask
  e <- liftIO (allocEntity alloc)
  liftIO (insert (storeOf @w @c w) (unEntity e) c)
  pure e

-- | Allocate an entity and insert two components.
{-# INLINE spawnWith2 #-}
spawnWith2
  :: forall w c d
   . (Component w c, Component w d)
  => EntityAllocator
  -> c
  -> d
  -> System w Entity
spawnWith2 alloc c d = do
  w <- ask
  e <- liftIO (allocEntity alloc)
  liftIO $ do
    insert (storeOf @w @c w) (unEntity e) c
    insert (storeOf @w @d w) (unEntity e) d
  pure e

-- | Insert or overwrite a component.
{-# INLINE insertC #-}
insertC :: forall w c. (Component w c) => Entity -> c -> System w ()
insertC (Entity e) c = do
  w <- ask
  liftIO (insert (storeOf @w @c w) e c)

-- | Remove a component.
{-# INLINE deleteC #-}
deleteC :: forall w c. (Component w c) => Entity -> System w ()
deleteC (Entity e) = do
  w <- ask
  liftIO (delete (storeOf @w @c w) e)

-- | Read a component. The entity must have it.
{-# INLINE getC #-}
getC :: forall w c. (Component w c) => Entity -> System w c
getC (Entity e) = do
  w <- ask
  liftIO (getComponent (storeOf @w @c w) e)

-- | Alias for 'insertC', for symmetry with 'getC'.
{-# INLINE setC #-}
setC :: forall w c. (Component w c) => Entity -> c -> System w ()
setC = insertC

-- | How many entities have component @c@.
{-# INLINE count #-}
count :: forall w c. (Component w c) => System w Int
count = do
  w <- ask
  liftIO (size (storeOf @w @c w))
