{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | A small but real game on dynamecs: enemies, bullets, a fixed timestep.
--
-- This exists to answer \"what does the code actually look like\", so it is a
-- whole program rather than a snippet: components, their Unbox instances, a
-- world, four systems, spawning, despawning, a main loop and a checksum.
module Main (main) where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (catMaybes)
import GHC.Generics (Generic)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM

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
-- A world is a plain record of stores. No registration step, no makeWorld, no
-- Template Haskell: 'Generic' is what lets Focus find a store by component type
-- at compile time.

data GameWorld = GameWorld
  !(SparseSet Position)
  !(SparseSet Velocity)
  !(SparseSet Health)
  !(SparseSet Ttl)
  !(SparseSet Player)
  !(SparseSet Enemy)
  !(SparseSet Bullet)
  deriving (Generic)

newGameWorld :: IO GameWorld
newGameWorld =
  GameWorld
    <$> newSparseSet 4096 512
    <*> newSparseSet 4096 512
    <*> newSparseSet 4096 512
    <*> newSparseSet 4096 512
    <*> newSparseSet 4096 8
    <*> newSparseSet 4096 512
    <*> newSparseSet 4096 512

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

spawnPlayer :: EntityAllocator -> System GameWorld Entity
spawnPlayer alloc = spawnT alloc (Position 0 0, Velocity 0 0)

spawnEnemy :: EntityAllocator -> Float -> Float -> System GameWorld Entity
spawnEnemy alloc x y =
  spawnT alloc (Position x y, Velocity (-10) 0, Enemy True, Health 3)

spawnBullet :: EntityAllocator -> Float -> Float -> System GameWorld Entity
spawnBullet alloc x y =
  spawnT alloc (Position x y, Velocity 40 0, Bullet True, Ttl 1.0)

-- ----------------------------------------------------------------- main loop

countOf :: forall c. (Component GameWorld c) => GameWorld -> IO Int
countOf = runSystem (count @GameWorld @c)

main :: IO ()
main = do
  w <- newWorld 4096 512
  alloc <- newEntityAllocator 4096

  p <- runSystem (spawnPlayer alloc) w
  putStrLn ("player spawned as " ++ show p)
  forM_ [0 .. 9 :: Int] $ \i ->
    void $ runSystem (spawnEnemy alloc (fromIntegral (100 + i * 10)) 5) w
  forM_ [0 .. 49 :: Int] $ \i ->
    void $ runSystem (spawnBullet alloc 0 (fromIntegral i * 0.1)) w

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
