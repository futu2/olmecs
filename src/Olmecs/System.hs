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
-- component type is the store's element type, and "Olmecs.Focus" finds the
-- store by type at compile time.
--
-- The system combinators are written in terms of the store's fused loops
-- ('Olmecs.Store.forEach', 'Olmecs.Store.mapInPlace') rather than a
-- per-entity class method. That is deliberate: a per-entity dictionary dispatch
-- inside the loop cost 2.3x in a comparable design, and fusing removes it.
module Olmecs.System
  ( System

    -- * The component constraint
    -- | @'Component' w c@ is the constraint every generic system needs: the
    -- world has a @SparseSet c@, and @c@ is unboxed so its dense array is
    -- contiguous. Exported because a user writing their own combinator on top
    -- of 'cmap'/'cmapM' has to name it in the signature; without
    -- it the only way to write such a function is to repeat both halves by
    -- hand and hope the 'HasStore' fundep resolves.
  , Component

    -- * Running
  , runSystem

    -- * Queries
  , cmap
  , cmapM
  , cmapPar
  , cmapParWith
  , CMap
  , ParCMap
  , ReadGroup
  , WriteGroup
  , forMemberC
  , forEachWithStore
  , cfold
  , ccollect

    -- * Single-entity operations
  , spawn
  , spawnMany
  , SpawnBatch (..)
  , InsertAll (..)
  , insertC
  , deleteC
  , getC

    -- * Destroying an entity
    -- | 'despawn' removes the entity from every store in the world, derived
    -- from the world's record type rather than listed by hand.
  , despawn

    -- * Folds and counts
  , ccount

    -- * Access to the world
  , askWorld
  , withStore
  , allocOf

    -- * Entities
  , Entity (..)
  , EntityAllocator
  , newEntityAllocator
  ) where

import Control.Concurrent (forkIOWithUnmask, getNumCapabilities)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , newEmptyMVar
  , newMVar
  , putMVar
  , takeMVar
  )
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM)
import Control.Monad.IO.Class (MonadIO (..))
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Vector.Unboxed.Mutable as UM
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Control.Monad.Trans.Reader

import Olmecs.Entity
import Olmecs.Focus
import Olmecs.Group
import Olmecs.Store

-- | Systems are @ReaderT world IO@: the world is read-only during a system,
-- and stores carry their own mutation (they are mutable arrays behind 'IO').
type System w a = ReaderT w IO a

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
-- Iteration: cmap for pure updates, cmapM for effects
-- ---------------------------------------------------------------------------
--
-- The old @mapC@ chose its traversal from the shape of the lambda (four
-- overlapping @Each@ instances). That made one name mean four different
-- operations and made a pair-valued component ambiguous with a two-component
-- group. The split is now explicit and follows apecs:
--
-- > cmap  (\(Position x y) -> Position (x + 1) y)        -- pure, in place
-- > cmap  (\(Position x y, Velocity vx vy)               -- pure, tuple group
-- >        -> Position (x + vx) (y + vy))
-- > cmap  (\(Entity e, Health h) -> Health (h - 1))      -- Entity is readable
-- > cmapM (\(Health h) -> liftIO (print h))               -- effect
--
-- A tuple is a /group of components/, never a component whose value is a pair.
-- That removes the old ambiguity: a pair-valued component must be a newtype.
--
-- 'Entity' is a virtual component. It has no store; reading it echoes the id of
-- the row the loop is already on. It can appear anywhere in a group, but a group
-- needs at least one stored component to have rows to iterate at all.

-- | The traversal for a pure @cmap@.
--
-- The class exists so the two hot shapes can be specialized: @c -> c@ is an
-- in-place dense map, and @(a, b) -> a@/@(a, b) -> b@ are the fused joins. Any
-- other group shape falls through to the generic loop.
class CMap w cx cy where
  cmapBy :: (cx -> cy) -> System w ()

-- One component, pure update: the fused in-place map, no entity list.
instance {-# OVERLAPPING #-} (Component w c) => CMap w c c where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO (mapInPlace (storeOf @w @c w) f)

-- Two components, write the first. The fused join reads both dense arrays and
-- writes one; which side is written is stated by which component the lambda
-- returns, not by argument order.
instance {-# OVERLAPPING #-} (Component w a, Component w b) => CMap w (a, b) a where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO $ forEachJoin
      (storeOf @w @b @(SparseSet b) w)
      (storeOf @w @a @(SparseSet a) w)
      (\b a -> f (a, b))

-- Two components, write the second.
instance {-# OVERLAPPING #-} (Component w a, Component w b) => CMap w (a, b) b where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO $ forEachJoin
      (storeOf @w @a @(SparseSet a) w)
      (storeOf @w @b @(SparseSet b) w)
      (\a b -> f (a, b))

-- Same type on both sides: without this, @(a, a) -> a@ would match both
-- two-component instances above and be rejected as overlapping.
instance {-# OVERLAPPING #-} (Component w a) => CMap w (a, a) a where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO (mapInPlace (storeOf @w @a w) (\a -> f (a, a)))

-- Two components where one side is the virtual Entity: no fused array
-- exists to join, so use the group loop. These heads are more specific than
-- the @(a, b) -> a@/@(a, b) -> b@ instances, which would otherwise demand a
-- Component for Entity and reject the call.
instance {-# OVERLAPPING #-} (Component w b) => CMap w (Entity, b) b where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO $ mapInPlaceWithEntity (storeOf @w @b w) (\e b -> f (Entity e, b))

instance {-# OVERLAPPING #-} (Component w a) => CMap w (a, Entity) a where
  {-# INLINE cmapBy #-}
  cmapBy f = do
    w <- ask
    liftIO $ mapInPlaceWithEntity (storeOf @w @a w) (\e a -> f (a, Entity e))

-- Everything else: read a group, write a group. This is the path for
-- @(Entity, c)@, for writing two components, and for any shape wider than two.
instance {-# OVERLAPPABLE #-} (ReadGroup w cx, WriteGroup w cy) => CMap w cx cy where
  {-# INLINE cmapBy #-}
  cmapBy = genericCmap

-- ---------------------------------------------------------------------------
-- The parallel dispatch
-- ---------------------------------------------------------------------------
--
-- Separate from 'CMap' on purpose. Adding a second method to 'CMap' changed the
-- dictionary shape and cost the serial join about 5% in the 10k benchmark; the
-- parallel path is opt-in, so it gets its own class and the serial one stays
-- exactly as it was.

-- | The parallel traversal for a pure @cmap@. Instances that know how to split
-- their stores provide a range body; the generic group instances use the
-- group-level split.
class ParCMap w cx cy where
  cmapParBy :: Int -> (cx -> cy) -> System w ()

instance {-# OVERLAPPING #-} (Component w c) => ParCMap w c c where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let ss = storeOf @w @c w
      n <- liveCount ss
      parChunks workers n $ \lo hi -> mapInPlaceRange ss lo hi f

instance {-# OVERLAPPING #-} (Component w a, Component w b) => ParCMap w (a, b) a where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let sa = storeOf @w @a @(SparseSet a) w
          sb = storeOf @w @b @(SparseSet b) w
      n <- liveCount sb
      aligned <- joinAligned sb sa
      parChunks workers n $ \lo hi ->
        forEachJoinRange sb sa lo hi aligned (\b a -> f (a, b))

instance {-# OVERLAPPING #-} (Component w a, Component w b) => ParCMap w (a, b) b where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let sa = storeOf @w @a @(SparseSet a) w
          sb = storeOf @w @b @(SparseSet b) w
      n <- liveCount sa
      aligned <- joinAligned sa sb
      parChunks workers n $ \lo hi ->
        forEachJoinRange sa sb lo hi aligned (\a b -> f (a, b))

instance {-# OVERLAPPING #-} (Component w a) => ParCMap w (a, a) a where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let ss = storeOf @w @a w
      n <- liveCount ss
      parChunks workers n $ \lo hi ->
        mapInPlaceRange ss lo hi (\a -> f (a, a))

instance {-# OVERLAPPING #-} (Component w b) => ParCMap w (Entity, b) b where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let ss = storeOf @w @b w
      n <- liveCount ss
      parChunks workers n $ \lo hi ->
        mapInPlaceWithEntityRange ss lo hi (\e b -> f (Entity e, b))

instance {-# OVERLAPPING #-} (Component w a) => ParCMap w (a, Entity) a where
  {-# INLINE cmapParBy #-}
  cmapParBy workers f = do
    w <- ask
    liftIO $ do
      let ss = storeOf @w @a w
      n <- liveCount ss
      parChunks workers n $ \lo hi ->
        mapInPlaceWithEntityRange ss lo hi (\e a -> f (a, Entity e))

instance {-# OVERLAPPABLE #-} (ReadGroup w cx, WriteGroup w cy) => ParCMap w cx cy where
  {-# INLINE cmapParBy #-}
  cmapParBy = genericParCmap

-- | The shared generic body for every non-specialized shape.
{-# INLINE genericCmap #-}
genericCmap
  :: forall w cx cy
   . (ReadGroup w cx, WriteGroup w cy)
  => (cx -> cy)
  -> System w ()
genericCmap f = do
  w <- ask
  liftIO (groupCmap w f)

-- | Iterate a component group, updating a component group in place.
{-# INLINE groupCmap #-}
groupCmap
  :: forall w cx cy
   . (ReadGroup w cx, WriteGroup w cy)
  => w
  -> (cx -> cy)
  -> IO ()
groupCmap w f = do
  rd <- prepareRead @w @cx w
  wr <- prepareWrite @w @cy w
  let onAligned i e = do
        x <- rd i e
        wr i e (f x)
      onPaired i e = do
        x <- readPaired @w @cx w i e
        writePaired @w @cy w i e (f x)
  runGroup @w @cx w refine onAligned onPaired
 where
  refine src ok
    | not ok = pure False
    | otherwise = writeGroupAligned @w @cy w src

-- | The range half of 'runGroup'. The parallel path gives each worker a
-- contiguous slice; the serial path calls it with @0@ and @n@.
{-# INLINE runGroupRange #-}
runGroupRange
  :: forall w cx
   . (ReadGroup w cx)
  => w
  -> Source
  -> Bool
  -> Int
  -> Int
  -> (Int -> Int -> IO ())
  -> (Int -> Int -> IO ())
  -> IO ()
runGroupRange w src aligned lo hi onAligned onPaired =
  if aligned then goAligned lo else goPaired lo
 where
  de = srcDense src
  goAligned !i
    | i >= hi = pure ()
    | otherwise = do
        e <- UM.unsafeRead de i
        onAligned i e
        goAligned (i + 1)
  goPaired !i
    | i >= hi = pure ()
    | otherwise = do
        e <- UM.unsafeRead de i
        ok <- groupExists @w @cx w e
        if ok then onPaired i e else pure ()
        goPaired (i + 1)

-- | The generic group loop. The source store drives the row count and entity
-- id; the aligned path is chosen only when every participating store has the
-- same dense prefix, otherwise every row is checked with 'groupExists'.
{-# INLINE runGroup #-}
runGroup
  :: forall w cx
   . (ReadGroup w cx)
  => w
  -> (Source -> Bool -> IO Bool)
  -> (Int -> Int -> IO ())
  -> (Int -> Int -> IO ())
  -> IO ()
runGroup w refine onAligned onPaired = do
  msrc <- groupSource @w @cx w
  case msrc of
    Nothing ->
      error
        "olmecs: cmap/cmapM needs at least one stored component in its group (Entity alone has no rows)"
    Just src -> do
      a0 <- groupAligned @w @cx w src
      aligned <- if a0 then refine src True else pure False
      runGroupRange @w @cx w src aligned 0 (srcCount src) onAligned onPaired

-- | Iterate a component group, running an effect and writing a result group.
--
-- @()@ is a valid result group, so a body that only observes (or mutates the
-- world through its own store calls) needs no separate name:
--
-- > cmapM (\(Health h) -> liftIO (print h))
{-# INLINE cmapM #-}
cmapM
  :: forall w cx cy
   . (ReadGroup w cx, WriteGroup w cy)
  => (cx -> System w cy)
  -> System w ()
cmapM f = do
  w <- ask
  let refine src ok
        | not ok = pure False
        | otherwise = writeGroupAligned @w @cy w src
      -- Do not use 'prepareRead' here: the body can insert or delete
      -- components, which may grow or replace a store's arrays. The per-row
      -- accessors re-read the current array pointer, which is what makes that
      -- safe.
      onAligned i e = do
        x <- readAligned @w @cx w i e
        y <- runReaderT (f x) w
        writeAligned @w @cy w i e y
      onPaired i e = do
        x <- readPaired @w @cx w i e
        y <- runReaderT (f x) w
        writePaired @w @cy w i e y
  liftIO (runGroup @w @cx w refine onAligned onPaired)

-- | Iterate, updating a component group in place.
{-# INLINE cmap #-}
cmap :: forall w cx cy. (CMap w cx cy) => (cx -> cy) -> System w ()
cmap = cmapBy @w

-- | The parallel form of 'cmap'. Uses all capabilities the RTS exposes; with
-- @-threaded@ absent (or @+RTS -N1@) it runs the same code serially.
--
-- Only the fused shapes are actually split: @c -> c@ and the two-component
-- joins. Other groups (Entity, tuple results, 3/4-component groups) currently
-- fall back to the serial 'cmap'; they are still correct, just not faster.
--
-- __Requirements and contract.__
--
-- * Compile with @-threaded@ and run with @+RTS -N@ for real parallelism;
--   otherwise this is a serial call plus the worker setup (which the threshold
--   below usually skips).
-- * The world must not be mutated concurrently: no other thread may
--   'insertC'\\/'deleteC'\\/'despawn' while this runs. The workers write
--   disjoint dense ranges, so concurrent reads and the body are fine.
-- * The body must be pure (that is the type) and must not use
--   @unsafePerformIO@ to observe or mutate shared state; workers run it on
--   different ranges and the evaluation order is not defined.
-- * A worker exception (or one from the chunk the caller runs) is caught and
--   rethrown on the calling thread after all chunks finish; the world may then
--   be partially updated, exactly as a serial exception would leave it.
{-# INLINE cmapPar #-}
cmapPar :: forall w cx cy. (ParCMap w cx cy) => (cx -> cy) -> System w ()
cmapPar = cmapParWith 0

-- | 'cmapPar' with an explicit worker count. @0@ or a negative number means
-- \"as many as the RTS exposes\"; the actual number is still capped by the
-- entity count and the minimum chunk size.
{-# INLINE cmapParWith #-}
cmapParWith :: forall w cx cy. (ParCMap w cx cy) => Int -> (cx -> cy) -> System w ()
cmapParWith = cmapParBy @w

-- | Below this many entities the fork\\/join cost is larger than the loop.
parThreshold :: Int
parThreshold = 32768

-- | Do not create a worker for fewer than this many entities.
parMinChunk :: Int
parMinChunk = 8192

-- | Split @[0, n)@ into contiguous chunks: the calling thread runs one, the
-- persistent pool runs the rest, and the caller waits for all of them. A chunk
-- below 'parThreshold' runs entirely on the calling thread.
--
-- Workers are persistent. The first call that needs @k - 1@ workers creates
-- them; later calls pay one 'MVar' put and take per chunk. The calling thread
-- runs one chunk too, so @k@ chunks still use @k@ capabilities without waking
-- @k@ threads. On 12 capabilities that took the 100 K speedup from ~2.4x
-- (fork per call) to ~2.9x, and 1 M from ~4.0x to ~5.1x. At 4 M the loop is
-- memory-bandwidth-bound and the change is within noise.
{-# INLINE parChunks #-}
parChunks :: Int -> Int -> (Int -> Int -> IO ()) -> IO ()
parChunks requested n action
  | requested <= 0 && n < parThreshold = action 0 n
  | otherwise = do
      caps <- getNumCapabilities
      let want = if requested <= 0 then caps else requested
          k = max 1 (min want (n `div` parMinChunk))
      if k <= 1
        then action 0 n
        else do
          let chunk = (n + k - 1) `div` k
              ranges = [(lo, min n (lo + chunk)) | lo <- [0, chunk .. n - 1]]
              (theirs, mine) = splitAt (k - 1) ranges
          -- The caller runs whatever is left after @k - 1@ worker chunks, which
          -- is normally exactly one range. Chunks are disjoint writes, and the
          -- caller is otherwise only waiting.
          pool <- ensurePool (k - 1)
          vars <- forM (zip (poolSlots pool) theirs) $ \(slot, (lo, hi)) -> do
            var <- newEmptyMVar :: IO (MVar (Either SomeException ()))
            putMVar slot (Job (action lo hi) var)
            pure var
          mineResult <- try (mapM_ (\(lo, hi) -> action lo hi) mine)
          results <- mapM takeMVar vars
          case [e | Left e <- mineResult : results] of
            (e : _) -> throwIO e
            [] -> pure ()

-- ---------------------------------------------------------------------------
-- The worker pool behind 'parChunks'
-- ---------------------------------------------------------------------------
--
-- One global pool, lazily created. Each worker has its own 'MVar' slot; a chunk
-- is placed in one slot and the caller waits on the job's result 'MVar'. The
-- obvious alternative -- one shared 'Chan' -- was measured first and was worse
-- than forking: at 100 K entities and 12 workers it gave 1.37x against 2.50x
-- for fork-per-call, because twelve workers dequeueing through one lock bounce
-- that lock across capabilities. One slot per worker removes the shared lock.
--
-- The pool grows but never shrinks. @cmapParWith 12@ on a 4-capability RTS
-- grows it to 12, which is what the caller asked for; automatic calls ask for
-- 'getNumCapabilities', so the common case creates exactly that many workers
-- once.
--
-- Nested submission is safe only because 'cmapPar' bodies are pure: a worker
-- cannot call back into the pool while it is running a chunk. Do not reuse this
-- helper for an effectful loop without making that check again.
data Job = Job (IO ()) (MVar (Either SomeException ()))

data Pool = Pool
  { poolSlots :: ![MVar Job]
  }

{-# NOINLINE poolVar #-}
poolVar :: MVar (Maybe Pool)
poolVar = unsafePerformIO (newMVar Nothing)

{-# INLINE ensurePool #-}
ensurePool :: Int -> IO Pool
ensurePool k =
  modifyMVar poolVar $ \mp -> case mp of
    Nothing -> do
      p <- growPool (Pool []) k
      pure (Just p, p)
    Just p
      | length (poolSlots p) >= k -> pure (Just p, p)
      | otherwise -> do
          p' <- growPool p k
          pure (Just p', p')

-- | Add slots/workers until there are at least @k@.
{-# INLINE growPool #-}
growPool :: Pool -> Int -> IO Pool
growPool p k = do
  slots <- mapM (const newEmptyMVar) [1 .. k - length (poolSlots p)]
  let slots' = poolSlots p ++ slots
  mapM_ (\slot -> forkIOWithUnmask (\unmask -> worker unmask slot)) slots
  pure (Pool slots')

{-# INLINE worker #-}
worker :: (forall a. IO a -> IO a) -> MVar Job -> IO ()
worker unmask slot = do
  Job act done <- takeMVar slot
  r <- unmask (try act)
  putMVar done r
  worker unmask slot

-- | The generic parallel body: the same group loop as 'groupCmap', split into
-- ranges. The aligned path prepares its readers and writers once, before the
-- split, so a worker does not fetch a store pointer per component per row; the
-- paired path still goes through 'readPaired'\\/'writePaired' per row. The fused
-- shapes above are still faster, but the gap is no longer an order of
-- magnitude.
{-# INLINE genericParCmap #-}
genericParCmap
  :: forall w cx cy
   . (ReadGroup w cx, WriteGroup w cy)
  => Int
  -> (cx -> cy)
  -> System w ()
genericParCmap workers f = do
  w <- ask
  liftIO $ do
    msrc <- groupSource @w @cx w
    case msrc of
      Nothing ->
        error
          "olmecs: cmapPar needs at least one stored component in its group (Entity alone has no rows)"
      Just src -> do
        a0 <- groupAligned @w @cx w src
        aligned <- if a0 then writeGroupAligned @w @cy w src else pure False
        rd <- prepareRead @w @cx w
        wr <- prepareWrite @w @cy w
        let onAligned i e = do
              x <- rd i e
              wr i e (f x)
            onPaired i e = do
              x <- readPaired @w @cx w i e
              writePaired @w @cy w i e (f x)
        parChunks workers (srcCount src) $ \lo hi ->
          runGroupRange @w @cx w src aligned lo hi onAligned onPaired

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

-- | How many entities have component @c@.
--
-- __This is the one operation that cannot infer its component.__ It takes no
-- value, and its result is a plain 'Int', so nothing in a call to 'ccount'
-- mentions @c@: @ccount@ is genuinely ambiguous and has to be applied to a type.
--
-- The fix is not to annotate, it is to say what you are counting:
--
-- > cfold (\n (Enemy _) -> n + 1) 0        -- same total, no @
--
-- Prefer that in user code. 'ccount' stays because it is the primitive and
-- because @ccount @w @c@ is sometimes clearer than a lambda that ignores its
-- argument.
{-# INLINE ccount #-}
ccount :: forall w c. (Component w c) => System w Int
ccount = do
  w <- ask
  liftIO (size (storeOf @w @c w))

-- | Fold every component of type @c@ into an accumulator, in dense order.
--
-- This is the general query: 'ccount', a sum, a maximum, "is any component
-- dead?", and all of statistics a game computes over a component set are one
-- 'cfold'. Before it existed the only options were a mutable cell threaded through 'cmap' or 'cmapM', or
-- 'withStore' and a manual loop.
--
-- Unlike 'ccount', this infers its component from the fold function, because the
-- lambda mentions a constructor:
--
-- > total <- cfold (\n (Health h) -> n + h) 0
-- > worst <- cfold (\m (Ttl t) -> max m t) 0
-- > dead  <- cfold (\n (Enemy _) -> n + 1) 0
--
-- No @ anywhere. The accumulator is strict, so a long fold does not build
-- thunks.
--
-- It is a pure fold over the store's dense array: no entity list is
-- materialised, and it does not allocate per component. If you need the entity
-- id as well as the component, use 'cmapM' with an @(Entity, c)@ group.
{-# INLINE cfold #-}
cfold
  :: forall w c a
   . (Component w c)
  => (a -> c -> a)
  -> a
  -> System w a
cfold f z = do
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
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

instance (TypeError SpawnTooMany) => InsertAll w (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x) where
  {-# INLINE insertAll #-}
  insertAll _ _ = error "olmecs: unreachable: spawn arity is checked at compile time"

-- | The message for a spawn tuple that is too long.
type SpawnTooMany =
  'Text "olmecs: spawn takes at most 9 components in one tuple."
    ':$$: 'Text ""
    ':$$: 'Text "Split the call, or spawn with a shorter tuple and insert the rest:"
    ':$$: 'Text ""
    ':$$: 'Text "    e <- spawn (a, b, c, d, e, f, g)"
    ':$$: 'Text "    insertC e h"
    ':$$: 'Text "    insertC e i"

-- | A value, or a tuple of values, that can be inserted into a freshly
-- allocated batch of entities.
--
-- The batch path is /not/ a loop of insertC: each component is inserted with
-- one Olmecs.Store.insertMany, which grows the store once and writes every
-- element with the arrays already in hand. That is why it exists -- the
-- per-entity constructor pays an IORef read per component per entity.
class SpawnBatch w t where
  insertBatch :: w -> [Int] -> [t] -> IO ()

instance {-# OVERLAPPABLE #-} (Component w c) => SpawnBatch w c where
  {-# INLINE insertBatch #-}
  insertBatch w es xs = insertMany (storeOf @w @c w) es xs

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b) => SpawnBatch w (a, b) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1) -> v1) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c) => SpawnBatch w (a, b, c) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2) -> v2) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d) => SpawnBatch w (a, b, c, d) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3) -> v3) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d, SpawnBatch w e) => SpawnBatch w (a, b, c, d, e) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3, _) -> v3) xs)
      >> insertBatch w es (map (\(_, _, _, _, v4) -> v4) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d, SpawnBatch w e, SpawnBatch w f) => SpawnBatch w (a, b, c, d, e, f) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _, _, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3, _, _) -> v3) xs)
      >> insertBatch w es (map (\(_, _, _, _, v4, _) -> v4) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, v5) -> v5) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d, SpawnBatch w e, SpawnBatch w f, SpawnBatch w g) => SpawnBatch w (a, b, c, d, e, f, g) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _, _, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _, _, _, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3, _, _, _) -> v3) xs)
      >> insertBatch w es (map (\(_, _, _, _, v4, _, _) -> v4) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, v5, _) -> v5) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, v6) -> v6) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d, SpawnBatch w e, SpawnBatch w f, SpawnBatch w g, SpawnBatch w h) => SpawnBatch w (a, b, c, d, e, f, g, h) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _, _, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _, _, _, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _, _, _, _, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3, _, _, _, _) -> v3) xs)
      >> insertBatch w es (map (\(_, _, _, _, v4, _, _, _) -> v4) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, v5, _, _) -> v5) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, v6, _) -> v6) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, _, v7) -> v7) xs)

instance {-# OVERLAPPING #-} (SpawnBatch w a, SpawnBatch w b, SpawnBatch w c, SpawnBatch w d, SpawnBatch w e, SpawnBatch w f, SpawnBatch w g, SpawnBatch w h, SpawnBatch w i) => SpawnBatch w (a, b, c, d, e, f, g, h, i) where
  {-# INLINE insertBatch #-}
  insertBatch w es xs =
    insertBatch w es (map (\(v0, _, _, _, _, _, _, _, _) -> v0) xs)
      >> insertBatch w es (map (\(_, v1, _, _, _, _, _, _, _) -> v1) xs)
      >> insertBatch w es (map (\(_, _, v2, _, _, _, _, _, _) -> v2) xs)
      >> insertBatch w es (map (\(_, _, _, v3, _, _, _, _, _) -> v3) xs)
      >> insertBatch w es (map (\(_, _, _, _, v4, _, _, _, _) -> v4) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, v5, _, _, _) -> v5) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, v6, _, _) -> v6) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, _, v7, _) -> v7) xs)
      >> insertBatch w es (map (\(_, _, _, _, _, _, _, _, v8) -> v8) xs)

-- | Allocate one entity per value and insert the values in a single
-- store-level pass per component.
--
-- > es <- spawnMany [(Position 0 0, Velocity 1 0) | i <- [1 .. n]]
--
-- The tuple may hold one component through nine, like spawn. Ids are handed
-- out in order, so the returned list lines up with the input list.
spawnMany :: forall w t. (HasAlloc w, SpawnBatch w t) => [t] -> System w [Entity]
{-# INLINE spawnMany #-}
spawnMany ts = do
  w <- ask
  liftIO $ do
    let a = allocOf w
    es <- mapM (const (allocEntity a)) ts
    insertBatch @w @t w (map unEntity es) ts
    pure es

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
-- This is the missing third of the entity-lifecycle trio: 'spawn' makes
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
-- > expired <- ccollect @_ @Ttl (\(Ttl t) -> t <= 0)
-- > mapM_ (despawn @World) expired
--
-- Naming the component is required here: a predicate over @c@ mentions no
-- constructor, so nothing fixes @c@ but this application. That is the one place
-- the old API's verbosity is unavoidable rather than accidental.
ccollect
  :: forall w c. (Component w c)
  => (c -> Bool) -> System w [Entity]
ccollect keep = do
  w <- ask
  let ss = storeOf @w @c w
  liftIO $ do
    es <- members ss
    fmap concat $ forM es $ \e -> do
      c <- getComponent ss e
      pure (if keep c then [Entity e] else [])
