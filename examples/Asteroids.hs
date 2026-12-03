{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

-- Three extensions, each doing a specific job. The other six this file used to
-- carry (DataKinds, DerivingStrategies, DerivingVia, GeneralizedNewtypeDeriving,
-- ScopedTypeVariables, TypeApplications) were left over from the hand-written
-- Unbox instances, and GHC2021 covers what remains of that work; dropping them
-- was verified by compiling with each removed, not assumed.
--
--   AllowAmbiguousTypes  'count' takes no value, so its component is only fixed
--                        by the @c@ in 'countOf's signature.
--   FlexibleContexts     that signature is @Component GameWorld c@, a type
--                        synonym over a non-type-variable argument.
--   TypeFamilies         GHC2021 does not imply it, and without it the
--                        'Component' constraint is reported as simplifiable.

-- | A small but real game on dynamecs: enemies, bullets, a fixed timestep.
--
-- This exists to answer \"what does the code actually look like\", so it is a
-- whole program rather than a snippet: components, a world, four systems,
-- spawning, despawning, a main loop and a checksum.
module Main (main) where

import Control.Monad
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
-- A world is a plain record of stores, plus the entity allocator. No
-- registration step, no makeWorld, no Template Haskell: 'Generic' is what lets
-- Focus find a field by type at compile time.
--
-- The allocator living here is the reason @spawn@ takes no allocator argument
-- and 'despawn' can return an id for reuse: both reach it through the world.

data GameWorld = GameWorld
  !(SparseSet Position)
  !(SparseSet Velocity)
  !(SparseSet Health)
  !(SparseSet Ttl)
  !(SparseSet Player)
  !(SparseSet Enemy)
  !(SparseSet Bullet)
  !EntityAllocator
  deriving (Generic)

-- Building the world used to be one @<*> newSparseSet cap hint@ per field, in
-- the right order, repeating the capacity seven times. It is now generic:
-- 'newWorld' reads each field's type and allocates the matching store, so adding
-- a component above is a one-line change and a transposition is impossible.

-- -------------------------------------------------------------------- systems
--
-- A system is @ReaderT world IO@. The world handle is read-only inside a system;
-- the arrays behind the stores are not.
--
-- Note what is *not* written: no @\@GameWorld@ and no @\@Ttl@ on these calls.
-- The world is fixed by the signature, and each component is fixed by the
-- constructor in the lambda, so GHC infers both. The remaining explicit type
-- applications in this file are only where inference genuinely has nothing to
-- go on.

-- | @position += velocity * dt@ over every entity that has both. One fused pass
-- over the two sparse sets: no entity list is materialised and no per-entity
-- dictionary is dispatched.
integrate :: Float -> System GameWorld ()
integrate dt =
  eachJoin $ \(Velocity vx vy) (Position px py) ->
    Position (px + vx * dt) (py + vy * dt)

-- | Burn down every TTL with a fused in-place map.
tickTtl :: Float -> System GameWorld ()
tickTtl dt = eachInPlace $ \(Ttl t) -> Ttl (t - dt)

-- | Despawn expired bullets and dead enemies.
--
-- This is the shape every game needs and few benchmarks exercise. You cannot
-- delete from a store while iterating it: 'delete' swap-removes, so the element
-- moved into the hole would be skipped. Collect first, then delete -- and
-- 'despawn' then removes the entity from every store, so no component can be
-- forgotten.
reap :: System GameWorld ()
reap = do
  expired <- collectWhere (\(Ttl t) -> t <= 0)
  mapM_ despawn expired
  hurt <- collectWhere (\(Enemy _) -> True)
  forM_ hurt $ \e -> do
    Health h <- getC e
    when (h <= 0) (despawn e)

-- ------------------------------------------------------------------ spawning
--
-- One function, not one per arity. The tuple fixes both the components and
-- their types, so nothing is annotated: there is no `@Position @Velocity` and no
-- `@GameWorld`, because the world is already fixed by the signature and each
-- component by its constructor.

spawnPlayer :: System GameWorld Entity
spawnPlayer = spawn (Position 0 0, Velocity 0 0)

spawnEnemy :: Float -> Float -> System GameWorld Entity
spawnEnemy x y =
  spawn (Position x y, Velocity (-10) 0, Enemy True, Health 3)

spawnBullet :: Float -> Float -> System GameWorld Entity
spawnBullet x y =
  spawn (Position x y, Velocity 40 0, Bullet True, Ttl 1.0)

-- ----------------------------------------------------------------- main loop

countOf :: forall c. (Component GameWorld c) => GameWorld -> IO Int
countOf = runSystem (count @GameWorld @c)

main :: IO ()
main = do
  w <- newWorld 4096 512

  p <- runSystem spawnPlayer w
  putStrLn ("player spawned as " ++ show p)
  forM_ [0 .. 9 :: Int] $ \i ->
    void $ runSystem (spawnEnemy (fromIntegral (100 + i * 10)) 5) w
  forM_ [0 .. 49 :: Int] $ \i ->
    void $ runSystem (spawnBullet 0 (fromIntegral i * 0.1)) w

  b0 <- countOf @Bullet w
  e0 <- countOf @Enemy w
  putStrLn ("before: bullets=" ++ show b0 ++ " enemies=" ++ show e0)

  let dt = 1 / 60 :: Float
      frame = do
        runSystem (integrate dt) w
        runSystem (tickTtl dt) w
        runSystem reap w
  forM_ [1 .. 120 :: Int] $ \_ -> frame

  b1 <- countOf @Bullet w
  e1 <- countOf @Enemy w
  Position px py <- runSystem (getC p) w
  putStrLn ("after:  bullets=" ++ show b1 ++ " enemies=" ++ show e1)
  putStrLn ("player at " ++ show (px, py))
  -- enemies walked left at 10/s for 2s, so the first should be near x = 80
  alive <- runSystem (collectWhere (\(Enemy _) -> True)) w
  case alive of
    (e : _) -> do
      Position ex _ <- runSystem (getC e) w
      putStrLn ("checksum: first enemy x = " ++ show ex
                ++ " (expect about 80)")
    [] -> putStrLn "checksum: no enemies left"
