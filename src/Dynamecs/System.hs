{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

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
  , collectWhere

    -- * Single-entity operations
  , spawnWith
  , spawnWith2
  , spawn
  , spawn2
  , spawn3
  , spawn4
  , spawnT
  , InsertAll (..)
  , insertC
  , deleteC
  , getC
  , setC

    -- * Destroying an entity
    -- | 'despawn' removes the entity from every store in the world, derived
    -- from the world's record type rather than listed by hand.
  , despawn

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

import Control.Monad (forM)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Reader
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM

import Dynamecs.Flat (FlatComp)

import Dynamecs.Entity
import Dynamecs.Focus
import Dynamecs.Store

-- | Systems are @ReaderT world IO@: the world is read-only during a system,
-- and stores carry their own mutation (they are mutable arrays behind 'IO').
type System w a = ReaderT w IO a

-- | A world @w@ can hold components of type @c@: it has a sparse set for them,
-- and @c@ is unboxed so the dense array is contiguous.
type Component w c = (FlatComp c, HasStore w c (SparseSet c))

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

-- ---------------------------------------------------------------------------
-- Whole-entity operations
-- ---------------------------------------------------------------------------

-- | Destroy an entity: remove it from every store in the world.
--
-- This is the operation whose absence made the example ugly. Without it,
-- despawning a four-component entity is four 'deleteC' calls that must all name
-- their component -- and if one is forgotten the entity survives half-alive, in
-- a state no query can see and no test catches unless it looks for it.
--
-- Walking the world generically removes that class of bug entirely: the set of
-- calls is derived from the world's record type, so adding a component cannot
-- leave a stale delete behind.
--
-- Costs one 'delete' per store the entity is /not/ in, which is a sparse-array
-- read each. That is the right trade: correctness by construction, at a cost
-- far below the per-entity work the store does anyway.
despawn :: forall w. (EachStore w) => Entity -> System w ()
despawn (Entity e) = do
  w <- ask
  liftIO $ eachStore w (deleteAt e)

-- | The per-store half of 'despawn', separated so the component type can be
-- bound: a lambda cannot introduce a type variable, and 'eachStore' is
-- rank-2 precisely so this one can be applied to every store in turn.
{-# INLINE deleteAt #-}
deleteAt :: forall a. StoreOps a => Int -> a -> IO ()
deleteAt = deleteFrom

-- | Spawn an entity with one component.
--
-- The apecs spelling is @newEntity (Position 0, Velocity 1)@, which takes one
-- tuple; this takes the same tuple, spelled as the components it is made of.
-- Tuple-shaped spawners for 2 and 3 components are 'spawn' below and
-- 'spawnWith2'; beyond that, spawn then 'insertC'.
spawn :: forall w c. (Component w c) => EntityAllocator -> c -> System w Entity
spawn = spawnWith

-- | Spawn an entity with two components.
spawn2
  :: forall w c d. (Component w c, Component w d)
  => EntityAllocator -> c -> d -> System w Entity
spawn2 = spawnWith2

-- | Spawn an entity with three components, which is where the 'spawnWith'
-- family stopped being enough for a real game.
spawn3
  :: forall w c d e2. (Component w c, Component w d, Component w e2)
  => EntityAllocator -> c -> d -> e2 -> System w Entity
spawn3 alloc c d e2 = do
  ent <- spawnWith2 alloc c d
  insertC @w @e2 ent e2
  pure ent

-- | Spawn an entity with four components.
spawn4
  :: forall w c d e2 f. (Component w c, Component w d, Component w e2, Component w f)
  => EntityAllocator -> c -> d -> e2 -> f -> System w Entity
spawn4 alloc c d e2 f = do
  ent <- spawnWith2 alloc c d
  insertC @w @e2 ent e2
  insertC @w @f ent f
  pure ent

-- | Every entity whose component of type @c@ satisfies the predicate.
--
-- This is the missing third of the entity-lifecycle trio: 'spawnWith' makes
-- entities, 'despawn' removes them, and this finds the ones to remove. Without
-- it, "delete everything whose TTL ran out" has to be written by hand against
-- 'members' and 'getComponent' -- six lines of plumbing that every game needs
-- and that belongs next to the store, not in the game.
--
-- __Read-only, and that is deliberate.__ It returns a list rather than deleting
-- inline because you cannot delete from a store while iterating it: 'delete'
-- swap-removes, so the element moved into the vacated slot would be skipped.
-- The pattern is:
--
-- > expired <- collectWhere @_ @Ttl (\(Ttl t) -> t <= 0)
-- > mapM_ (despawn @World) expired
--
-- Naming the component is required here: a predicate over @c@ mentions no
-- constructor, so nothing fixes @c@ but this application. That is the one place
-- the old API's verbosity is unavoidable rather than accidental.
collectWhere
  :: forall w c. (Component w c)
  => (c -> Bool) -> System w [Entity]
collectWhere keep = do
  w <- ask
  let ss = storeOf @w @c w
  liftIO $ do
    es <- members ss
    fmap concat $ forM es $ \e -> do
      c <- getComponent ss e
      pure (if keep c then [Entity e] else [])

-- ---------------------------------------------------------------------------
-- Spawning from a tuple
-- ---------------------------------------------------------------------------
--
-- @spawn3 alloc a b c@ / @spawn4 alloc a b c d@ were the wrong shape: they made
-- the arity part of the function name, so a world that grew a component renamed
-- its spawn calls, and every one of them needed type applications to say which
-- component went where.
--
-- A tuple says it once and says it in the arguments:
--
-- > spawn alloc (Position 0 0, Velocity 1 0)
-- > spawn alloc (Position 0 0, Velocity 1 0, Health 3)
--
-- Nothing is annotated, because each component type is fixed by the constructor
-- in the tuple. Arity stops being part of the API.

-- | A tuple of components to insert on a new entity.
class InsertAll w t where
  insertAll :: Entity -> t -> System w ()

instance {-# OVERLAPPABLE #-} (Component w c) => InsertAll w c where
  {-# INLINE insertAll #-}
  insertAll = insertC

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b) => InsertAll w (a, b) where
  {-# INLINE insertAll #-}
  insertAll e (a, b) = insertAll e a >> insertAll e b

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b, InsertAll w c) => InsertAll w (a, b, c) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c) = insertAll e a >> insertAll e (b, c)

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d)
      => InsertAll w (a, b, c, d) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d) = insertAll e a >> insertAll e (b, c, d)

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f)
      => InsertAll w (a, b, c, d, f) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f) = insertAll e a >> insertAll e (b, c, d, f)

-- | Allocate an entity and insert a component, or a tuple of them.
--
-- @spawn alloc (Position 0 0, Velocity 1 0)@. The tuple may hold one component
-- through five; beyond that, spawn and 'insertC'.
spawnT :: (InsertAll w t) => EntityAllocator -> t -> System w Entity
spawnT alloc t = do
  e <- liftIO (allocEntity alloc)
  insertAll e t
  pure e
