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
-- A world is a list of component types:
--
-- > type W = World '[Position, Velocity]
--
-- The allocator is part of 'World', so a system finds it without being given
-- it: @spawn@ and 'despawn' take only what they are inserting or removing.
--
-- No Template Haskell, no @Component@ class, no @Storage@ type family: the
-- component type is the store's element type, and "Dynamecs.Focus" finds the
-- store by type at compile time.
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
    -- of 'mapC' has to name it in the signature; without
    -- it the only way to write such a function is to repeat both halves by
    -- hand and hope the 'HasStore' fundep resolves.
  , Component

    -- * Running
  , runSystem

    -- * Queries
  , mapC
  , Each (..)
  , forMemberC
  , forEachWithStore
  , foldC
  , collectC

    -- * Single-entity operations
  , spawn
  , spawnWith
  , spawnWith2
  , InsertAll (..)
  , insertC
  , deleteC
  , getC
  , setC

    -- * Destroying an entity
    -- | 'despawn' removes the entity from every store in the world, derived
    -- from the world's record type rather than listed by hand.
  , despawn

    -- * Folds and counts
  , countC

    -- * Access to the world
  , askWorld
  , withStore
  , allocOf

    -- * Entities
  , Entity (..)
  , EntityAllocator
  , newEntityAllocator
  ) where

import Control.Monad (forM)
import Control.Monad.IO.Class (MonadIO (..))
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Control.Monad.Trans.Reader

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

-- ---------------------------------------------------------------------------
-- One iterator, dispatched by the shape of the function you pass
-- ---------------------------------------------------------------------------
--
-- There used to be four names here -- 'mapC', 'eachWith', 'eachInPlace',
-- 'eachJoin' -- and picking one was the user's job. That was the wrong split:
-- whether the body is a pure update or an effect, and how many components it
-- touches, is already written in the lambda. The compiler can see it; the name
-- should not have to repeat it.
--
-- So there is one 'mapC', and an 'Each' class over the function's shape:
--
-- > each (\(Position x y) -> Position (x + 1) y)          -- update in place
-- > each (\(Velocity v) -> liftIO (print v))              -- effect
-- > each (\(Velocity vx vy, Position px py)              -- join, write Position
-- >       -> Position (px + vx) (py + vy))
-- > each (\e (Ttl t) -> ...)                             -- entity + component
--
-- The two-component form takes a *tuple* and returns the component to write
-- back, so which side is written is stated by the lambda rather than implied by
-- argument order. That matters: an @a -> b -> b@ convention is easy to get
-- backwards, and getting it backwards still typechecks when both components have
-- the same representation.
--
-- __One limit worth knowing.__ A component that is itself a pair (the store is
-- allowed to hold one -- @SparseSet (Float, Float)@ is a valid component) is
-- ambiguous with the two-component tuple form, because @((a, b) -> (a, b))@ and
-- @((a, b) -> b)@ both match a lambda like @\(x, y) -> (x + y, 0)@. GHC reports
-- it as an ambiguous instance rather than doing the wrong thing, so it is a
-- compile error and not a silent bug. No world in this repository holds a pair
-- as a component; if one needs to, name the component in a type annotation.

-- | The shapes 'mapC' accepts. Selecting among them is instance resolution, not
-- a runtime test: the chosen clause is visible in @-ddump-simpl@ as the fused
-- loop it becomes.
class Each w f where
  eachBy :: f -> System w ()

-- One component, pure update: the fused in-place map, no entity list.
instance {-# OVERLAPPABLE #-} (Component w c) => Each w (c -> c) where
  {-# INLINE eachBy #-}
  eachBy f = do
    w <- ask
    liftIO (mapInPlace (storeOf @w @c w) f)

-- One component, effectful.
instance {-# OVERLAPPABLE #-} (Component w c) => Each w (c -> System w ()) where
  {-# INLINE eachBy #-}
  eachBy f = do
    w <- ask
    let ss = storeOf @w @c w
    liftIO $ forEach ss (\_ c -> runReaderT (f c) w)

-- Entity and component, effectful. Needed often enough -- "which entity is
-- this" shows up in despawning and in anything that records ids -- that it gets
-- its own shape rather than forcing callers to reconstruct the entity.
instance {-# OVERLAPPABLE #-} (Component w c) => Each w (Entity -> c -> System w ()) where
  {-# INLINE eachBy #-}
  eachBy f = do
    w <- ask
    let ss = storeOf @w @c w
    liftIO $ forEach ss (\e c -> runReaderT (f (Entity e) c) w)

-- Two components: read the pair, write back the second. This is the fused join,
-- and it is the one that makes "position += velocity" cheap: both sparse arrays
-- are read once, outside the loop.
instance {-# OVERLAPPABLE #-} (Component w a, Component w b) => Each w ((a, b) -> b) where
  {-# INLINE eachBy #-}
  eachBy f = do
    w <- ask
    liftIO $ forEachJoin
      (storeOf @w @a @(SparseSet a) w)
      (storeOf @w @b @(SparseSet b) w)
      (\a b -> f (a, b))

-- | Iterate, with the traversal chosen from the function you pass.
--
-- @mapC@ is the only iterator. What it does is decided by the shape of the
-- argument:
--
-- > each (\(Position x y) -> Position (x + 1) y)     -- in place, one component
-- > each (\(Velocity v) -> liftIO (print v))         -- effect, one component
-- > each (\e (Health h) -> ...)                      -- effect, entity + component
-- > each (\(Velocity vx vy, Position px py)          -- join; writes Position
-- >       -> Position (px + vx) (py + vy))
--
-- There is nothing to choose and no type application required: the component
-- types come from the constructors, and the traversal comes from the shape.
--
-- The join form names the component to write by returning it, so the written
-- side is explicit rather than positional.
{-# INLINE mapC #-}
mapC :: forall w f. (Each w f) => f -> System w ()
mapC = eachBy @w


-- | Run an action for a specific entity if it has the component.
{-# INLINE forMemberC #-}
forMemberC
  :: forall w c
   . (Component w c)
  => Entity
  -> (c -> System w ())
  -> System w ()
forMemberC (Entity e) f = do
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
   . (HasAlloc w, Component w c)
  => c
  -> System w Entity
spawnWith c = do
  w <- ask
  e <- liftIO (allocEntity (allocOf w))
  liftIO (insert (storeOf @w @c w) (unEntity e) c)
  pure e

-- | Allocate an entity and insert two components.
{-# INLINE spawnWith2 #-}
spawnWith2
  :: forall w c d
   . (HasAlloc w, Component w c, Component w d)
  => c
  -> d
  -> System w Entity
spawnWith2 c d = do
  w <- ask
  e <- liftIO (allocEntity (allocOf w))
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
--
-- __This is the one operation that cannot infer its component.__ It takes no
-- value, and its result is a plain 'Int', so nothing in a call to 'countC'
-- mentions @c@: @countC@ is genuinely ambiguous and has to be applied to a type.
--
-- The fix is not to annotate, it is to say what you are counting:
--
-- > foldC (\n (Enemy _) -> n + 1) 0        -- same total, no @
--
-- Prefer that in user code. 'countC' stays because it is the primitive and
-- because @countC @w @c@ is sometimes clearer than a lambda that ignores its
-- argument.
{-# INLINE countC #-}
countC :: forall w c. (Component w c) => System w Int
countC = do
  w <- ask
  liftIO (size (storeOf @w @c w))

-- | Fold every component of type @c@ into an accumulator, in dense order.
--
-- This is the general query: 'countC', a sum, a maximum, "is any component
-- dead?", and all of statistics a game computes over a component set are one
-- 'foldC'. Before it existed the only options were a mutable cell threaded through 'mapC', or
-- 'withStore' and a manual loop.
--
-- Unlike 'countC', this infers its component from the fold function, because the
-- lambda mentions a constructor:
--
-- > total <- foldC (\n (Health h) -> n + h) 0
-- > worst <- foldC (\m (Ttl t) -> max m t) 0
-- > dead  <- foldC (\n (Enemy _) -> n + 1) 0
--
-- No @ anywhere. The accumulator is strict, so a long fold does not build
-- thunks.
--
-- It is a pure fold over the store's dense array: no entity list is
-- materialised, and it does not allocate per component. If you need the entity
-- id as well as the component, use 'mapC' with the entity form.
{-# INLINE foldC #-}
foldC
  :: forall w c a
   . (Component w c)
  => (a -> c -> a)
  -> a
  -> System w a
foldC f z = do
  w <- ask
  liftIO (foldComponents (storeOf @w @c w) f z)


-- ---------------------------------------------------------------------------
-- Whole-entity operations
-- ---------------------------------------------------------------------------

-- | Destroy an entity: remove it from every store in the world, and return its
-- id to the allocator.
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
-- Returning the id matters as much as the deletes. 'despawn' used to remove the
-- components and leave the id allocated forever, because the allocator lived
-- outside the world and this function could not see it; a game that spawns and
-- despawns bullets leaked one id per bullet. The allocator being a world field
-- is what makes reclaiming it possible -- and 'freeEntity' is idempotent, so a
-- double 'despawn' cannot hand the same id out twice.
--
-- Costs one 'delete' per store the entity is /not/ in, which is a sparse-array
-- read each. That is the right trade: correctness by construction, at a cost
-- far below the per-entity work the store does anyway.
despawn :: forall w. (EachStore w, HasAlloc w) => Entity -> System w ()
despawn (Entity e) = do
  w <- ask
  liftIO $ do
    eachStore w (deleteAt e)
    freeEntity (allocOf w) (Entity e)

-- | The per-store half of 'despawn', separated so the component type can be
-- bound: a lambda cannot introduce a type variable, and 'eachStore' is
-- rank-2 precisely so this one can be applied to every store in turn.
{-# INLINE deleteAt #-}
deleteAt :: forall a. StoreOps a => Int -> a -> IO ()
deleteAt = deleteFrom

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

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b, InsertAll w c)
      => InsertAll w (a, b, c) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c) = insertAll e a >> insertAll e (b, c)

instance {-# OVERLAPPING #-} (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d)
      => InsertAll w (a, b, c, d) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d) = insertAll e a >> insertAll e (b, c, d)

instance {-# OVERLAPPING #-}
      (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f)
      => InsertAll w (a, b, c, d, f) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f) = insertAll e a >> insertAll e (b, c, d, f)

instance {-# OVERLAPPING #-}
      (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f,
       InsertAll w g)
      => InsertAll w (a, b, c, d, f, g) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f, g) = insertAll e a >> insertAll e (b, c, d, f, g)

instance {-# OVERLAPPING #-}
      (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f,
       InsertAll w g, InsertAll w h)
      => InsertAll w (a, b, c, d, f, g, h) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f, g, h) =
    insertAll e a >> insertAll e (b, c, d, f, g, h)

instance {-# OVERLAPPING #-}
      (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f,
       InsertAll w g, InsertAll w h, InsertAll w i)
      => InsertAll w (a, b, c, d, f, g, h, i) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f, g, h, i) =
    insertAll e a >> insertAll e (b, c, d, f, g, h, i)

instance {-# OVERLAPPING #-}
      (InsertAll w a, InsertAll w b, InsertAll w c, InsertAll w d, InsertAll w f,
       InsertAll w g, InsertAll w h, InsertAll w i, InsertAll w j)
      => InsertAll w (a, b, c, d, f, g, h, i, j) where
  {-# INLINE insertAll #-}
  insertAll e (a, b, c, d, f, g, h, i, j) =
    insertAll e a >> insertAll e (b, c, d, f, g, h, i, j)

-- Ten and beyond. These instances exist only to replace GHC's fallback error
-- with one that names the real problem. Without them a ten-tuple matches the
-- single-component instance and is reported as "world has no store for
-- component (A, B, ...)", which sends the reader to their world declaration
-- when the actual mistake is the arity of this spawn call.
--
-- The list is enumerated to 24 because there is no way to write "any tuple of
-- ten or more" as an instance: tuples are ordinary type constructors, so each
-- arity needs its own. Past 24 the old message comes back, which is a limit
-- worth knowing about but not one worth generating code for -- a call with 25
-- positional components has a bigger problem than the error text.

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "dynamecs: unreachable: spawn arity is checked at compile time"

-- | The message for a spawn tuple that is too long.
type SpawnTooMany =
  'Text "dynamecs: spawn takes at most 9 components in one tuple."
    ':$$: 'Text ""
    ':$$: 'Text "Split the call, or spawn with a shorter tuple and insert the rest:"
    ':$$: 'Text ""
    ':$$: 'Text "    e <- spawn (a, b, c, d, e, f, g)"
    ':$$: 'Text "    insertC e h"
    ':$$: 'Text "    insertC e i"

-- | Allocate an entity and insert a component, or a tuple of them.
--
-- @spawn (Position 0 0, Velocity 1 0)@. The tuple may hold one component
-- through nine; a longer one is rejected at compile time with a message saying
-- so and pointing at 'insertC'.
--
-- The limit is the tuple's, not the world's -- a world may declare any number of
-- components. Nine is where the hand-written instance list stops, and past it
-- the useful advice is "split the call", which is what the 'TypeError' says.
--
-- The allocator is a field of the world, so there is no second argument: it is
-- found by type the same way stores are. One component is still written without
-- a tuple -- @spawn (Position 0 0)@ -- via the @InsertAll w c@ instance.
spawn :: forall w t. (HasAlloc w, InsertAll w t) => t -> System w Entity
{-# INLINE spawn #-}
spawn t = do
  w <- ask
  e <- liftIO (allocEntity (allocOf w))
  insertAll e t
  pure e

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
-- > expired <- collectC @_ @Ttl (\(Ttl t) -> t <= 0)
-- > mapM_ (despawn @World) expired
--
-- Naming the component is required here: a predicate over @c@ mentions no
-- constructor, so nothing fixes @c@ but this application. That is the one place
-- the old API's verbosity is unavoidable rather than accidental.
collectC
  :: forall w c. (Component w c)
  => (c -> Bool) -> System w [Entity]
collectC keep = do
  w <- ask
  let ss = storeOf @w @c w
  liftIO $ do
    es <- members ss
    fmap concat $ forM es $ \e -> do
      c <- getComponent ss e
      pure (if keep c then [Entity e] else [])
