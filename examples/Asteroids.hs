{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

-- Four extensions, each doing a specific job. The other five this file used to
-- carry (DerivingStrategies, DerivingVia, GeneralizedNewtypeDeriving,
-- ScopedTypeVariables, TypeApplications) were left over from the hand-written
-- Unbox instances, and GHC2021 covers what remains of that work; dropping them
-- was verified by compiling with each removed, not assumed.
--
--   AllowAmbiguousTypes  'count' takes no value, so its component is only fixed
--                        by the @c@ in its type application.
--   DataKinds            the world is a list of component types, @'[Position,
--                        ...]@, so the promoted-list syntax has to be available.
--   FlexibleContexts     a signature like @Component GameWorld c@ is a type
--                        synonym over a non-type-variable argument.
--   TypeFamilies         GHC2021 does not imply it, and without it the
--                        'Component' constraint is reported as simplifiable.
--                        The world's lookup is a class, not a family, but
--                        @Component@ still expands through one.

-- | A small but real game on dynamecs: enemies, bullets, a fixed timestep.
--
-- This exists to answer \"what does the code actually look like\", so it is a
-- whole program rather than a snippet: components, a world, four systems,
-- spawning, despawning, a main loop and a checksum.
--
-- __A system is a monad.__ @System w a@ is @ReaderT w IO a@, so systems compose
-- with @do@, @mapM_@, @replicateM_@ -- anything that works on a monad works here,
-- and a system can call another system directly. Read the @frame@ and @game@
-- functions below for that shape; 'runSystem' appears exactly once, at the
-- boundary where the game meets @main@.
module Main (main) where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
import GHC.Generics (Generic)

import Dynamecs

-- ------------------------------------------------------------------ components
--
-- This is the entire cost of declaring a component: a type, and
-- `deriving (Generic)`. No Unbox instance, no vector instances, no Template
-- Haskell. The store derives the component's byte layout from its Generic
-- representation, so anything that is a product of primitive fields works.
--
-- Two Float fields is still the special case -- it is the packed SIMD layout --
-- but nothing here has to say so.

data Position = Position !Float !Float deriving (Generic, Eq, Show)
data Velocity = Velocity !Float !Float deriving (Generic, Eq, Show)
newtype Health = Health Int deriving (Generic, Eq, Show)
newtype Ttl = Ttl Float deriving (Generic, Eq, Show)

-- Markers. The Bool payload is arbitrary; a marker needs *a* field to be a
-- storable record, and one byte is the smallest that gives.
newtype Player = Player Bool deriving (Generic, Eq, Show)
newtype Enemy = Enemy Bool deriving (Generic, Eq, Show)
newtype Bullet = Bullet Bool deriving (Generic, Eq, Show)

-- ------------------------------------------------------------------- the world
--
-- This is the whole declaration: a list of component types. Nothing else has to
-- be said. There is no record, no @SparseSet@ around each component, and no
-- @EntityAllocator@ field to remember -- the allocator is part of 'World', and
-- 'newWorld' builds it alongside the stores.
--
-- The world owning its allocator is why @spawn@ takes no allocator argument and
-- 'despawn' can hand an id back for reuse: both reach it through the world.

type GameWorld = World
  '[ Position, Velocity, Health, Ttl, Player, Enemy, Bullet ]

-- Adding a component is appending a type to that list. There is nothing to keep
-- in step: no field order to match against a constructor, and no separate
-- allocation of a store to go stale. Naming the same component twice is a
-- compile error rather than a second store that reads and writes diverge.

-- -------------------------------------------------------------------- systems
--
-- Note what is *not* written: no @\@GameWorld@ and no @\@Ttl@ on these calls.
-- The world is fixed by the signature, and each component is fixed by the
-- constructor in the lambda, so GHC infers both. The remaining explicit type
-- applications in this file are only where inference genuinely has nothing to
-- go on -- which is 'count', because it takes no value to infer from.

-- | @position += velocity * dt@ over every entity that has both. One fused pass
-- over the two sparse sets: no entity list is materialised and no per-entity
-- dictionary is dispatched.
integrate :: Float -> System GameWorld ()
integrate dt =
  each $ \(Velocity vx vy, Position px py) ->
    Position (px + vx * dt) (py + vy * dt)

-- | Burn down every TTL with a fused in-place map.
tickTtl :: Float -> System GameWorld ()
tickTtl dt = each $ \(Ttl t) -> Ttl (t - dt)

-- | Despawn expired bullets and dead enemies.
--
-- This is the shape every game needs and few benchmarks exercise. You cannot
-- delete from a store while iterating it: 'delete' swap-removes, so the element
-- moved into the hole would be skipped. Collect first, then delete -- and
-- 'despawn' then removes the entity from every store, and returns its id.
reap :: System GameWorld ()
reap = do
  expired <- collectWhereC (\(Ttl t) -> t <= 0)
  mapM_ despawn expired
  hurt <- collectWhereC (\(Enemy _) -> True)
  forM_ hurt $ \e -> do
    Health h <- getC e
    when (h <= 0) (despawn e)

-- | One tick of the simulation. This is composition, not sequencing: the three
-- systems below are ordinary monadic actions, and running them in order is just
-- @do@-notation. Nothing here knows about 'IO' or about 'runSystem'.
frame :: Float -> System GameWorld ()
frame dt = do
  integrate dt
  tickTtl dt
  reap

-- ------------------------------------------------------------------ spawning

spawnPlayer :: System GameWorld Entity
spawnPlayer = spawn (Position 0 0, Velocity 0 0)

spawnEnemy :: Float -> Float -> System GameWorld Entity
spawnEnemy x y =
  spawn (Position x y, Velocity (-10) 0, Enemy True, Health 3)

spawnBullet :: Float -> Float -> System GameWorld Entity
spawnBullet x y =
  spawn (Position x y, Velocity 40 0, Bullet True, Ttl 1.0)

-- | The opening wave. A loop over 'spawn' is a loop inside the monad --
-- @forM_@ over 'System' actions -- not a sequence of separate runs.
spawnWave :: System GameWorld ()
spawnWave = do
  forM_ [0 .. 9 :: Int] $ \i ->
    void $ spawnEnemy (fromIntegral (100 + i * 10)) 5
  forM_ [0 .. 49 :: Int] $ \i ->
    void $ spawnBullet 0 (fromIntegral i * 0.1)

-- ----------------------------------------------------------------- the game
--
-- The whole program is one system, and almost none of it is about @IO@. 'count'
-- is used directly rather than through a @countOf@ helper: inside a system it
-- already has the world, so there is nothing to wrap.
--
-- Reporting is gathered into a list of lines and printed once at the end. That
-- is not ceremony: mixed with the simulation it would put a 'liftIO' between
-- every step, which is exactly the shape this example is here to show is not
-- needed.

game :: System GameWorld ()
game = do
  p <- spawnPlayer
  spawnWave

  -- Counting by folding. 'count' would need @countC @GameWorld @Bullet@ -- it
  -- takes no value, so nothing in the call mentions the component and GHC has
  -- nothing to infer from. Naming the constructor in a fold fixes that, and it
  -- reads like the other folds a game writes (sum a health, take a max TTL).
  b0 <- foldC (\n (Bullet _) -> n + (1 :: Int)) 0
  e0 <- foldC (\n (Enemy _) -> n + (1 :: Int)) 0

  -- 120 frames at a fixed 1/60 s step. The loop body is a system action, so
  -- this is @replicateM_@ over the monad, not 120 separate runs.
  let dt = 1 / 60 :: Float
  replicateM_ 120 (frame dt)

  b1 <- foldC (\n (Bullet _) -> n + (1 :: Int)) 0
  e1 <- foldC (\n (Enemy _) -> n + (1 :: Int)) 0
  Position px py <- getC p
  -- enemies walked left at 10/s for 2s, so the first should be near x = 80
  alive <- collectWhereC (\(Enemy _) -> True)
  checksum <- case alive of
    (e : _) -> do
      Position ex _ <- getC e
      pure ["checksum: first enemy x = " ++ show ex ++ " (expect about 80)"]
    [] -> pure ["checksum: no enemies left"]

  liftIO $ mapM_ putStrLn $
    [ "player spawned as " ++ show p
    , "before: bullets=" ++ show b0 ++ " enemies=" ++ show e0
    , "after:  bullets=" ++ show b1 ++ " enemies=" ++ show e1
    , "player at " ++ show (px, py)
    ] ++ checksum

main :: IO ()
main = do
  w <- newWorld @GameWorld 4096 512
  runSystem game w
