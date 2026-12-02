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
-- A component is any Unboxed type. Two Float fields is the special case that
-- gets SIMD storage; everything else is a plain sparse set. Nothing here names a
-- storage type -- the world record does that.

data Position = Position !Float !Float deriving (Generic, Eq, Show)
data Velocity = Velocity !Float !Float deriving (Generic, Eq, Show)

-- These carry one field, so their Unbox instances are derived rather than
-- written; see the section below.
newtype Health = Health Int deriving stock (Eq, Show)
newtype Ttl = Ttl Float deriving stock (Eq, Show)

-- Markers. A Bool payload because an 'Unbox' instance needs something to store.
newtype Player = Player Bool deriving stock (Eq, Show)
newtype Enemy = Enemy Bool deriving stock (Eq, Show)
newtype Bullet = Bullet Bool deriving stock (Eq, Show)

-- ------------------------------------------------------------- Unbox instances
--
-- This is the part people ask about, so it is shown at its real size.
--
-- A component must be 'U.Unbox' for its dense array to be contiguous. Writing
-- those two instances by hand is about 20 lines per component, which for a
-- seven-component world is more code than the game logic. There are two ways to
-- avoid it, and both work:
--
--   1. A single unboxed field -- @deriving newtype@ over the underlying vector.
--      Three lines per component instead of twenty.
--   2. Several fields -- make the component a newtype over a *tuple*, so the
--      underlying vector is @U.Vector (Float, Float)@, which the vector package
--      already provides. Same three lines.
--
-- The tuple form does not get SIMD storage, because 'StorageOf' looks at the
-- 'Generic' shape and a tuple is one field, not two Floats. That is the trade:
-- pay 20 lines to have @Position@ match the two-float shape and get @addps@, or
-- pay 3 and get the sparse path. For a hot loop, pay the 20.

newtype instance U.Vector Health = VHealth (U.Vector Int)
newtype instance U.MVector s Health = MVHealth (U.MVector s Int)
deriving newtype instance U.Unbox Health
deriving newtype instance GM.MVector U.MVector Health
deriving newtype instance G.Vector U.Vector Health

newtype instance U.Vector Ttl = VTtl (U.Vector Float)
newtype instance U.MVector s Ttl = MVTtl (U.MVector s Float)
deriving newtype instance U.Unbox Ttl
deriving newtype instance GM.MVector U.MVector Ttl
deriving newtype instance G.Vector U.Vector Ttl

-- A zero-field marker still needs an instance; back it with Bool, so the dense
-- array is one byte per entity.
newtype instance U.Vector Player = VPlayer (U.Vector Bool)
newtype instance U.MVector s Player = MVPlayer (U.MVector s Bool)
deriving newtype instance U.Unbox Player
deriving newtype instance GM.MVector U.MVector Player
deriving newtype instance G.Vector U.Vector Player

newtype instance U.Vector Enemy = VEnemy (U.Vector Bool)
newtype instance U.MVector s Enemy = MVEnemy (U.MVector s Bool)
deriving newtype instance U.Unbox Enemy
deriving newtype instance GM.MVector U.MVector Enemy
deriving newtype instance G.Vector U.Vector Enemy

newtype instance U.Vector Bullet = VBullet (U.Vector Bool)
newtype instance U.MVector s Bullet = MVBullet (U.MVector s Bool)
deriving newtype instance U.Unbox Bullet
deriving newtype instance GM.MVector U.MVector Bullet
deriving newtype instance G.Vector U.Vector Bullet

-- Position and Velocity are the hot pair, so they are written out by hand: those
-- twenty lines buy the two-float 'Generic' shape, and that is what selects the
-- SIMD storage for 'eachJoin' below.

newtype instance U.Vector Position = VPosition (U.Vector Float)
newtype instance U.MVector s Position = MVPosition (U.MVector s Float)
instance U.Unbox Position
instance GM.MVector U.MVector Position where
  basicLength (MVPosition v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVPosition v) = MVPosition (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVPosition a) (MVPosition b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVPosition <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVPosition v) i =
    Position <$> GM.basicUnsafeRead v (i * 2) <*> GM.basicUnsafeRead v (i * 2 + 1)
  basicUnsafeWrite (MVPosition v) i (Position x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVPosition v) = GM.basicInitialize v
instance G.Vector U.Vector Position where
  basicLength (VPosition v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VPosition v) = VPosition (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VPosition v) i =
    Position <$> G.basicUnsafeIndexM v (i * 2) <*> G.basicUnsafeIndexM v (i * 2 + 1)
  basicUnsafeFreeze (MVPosition v) = VPosition <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VPosition v) = MVPosition <$> G.basicUnsafeThaw v

newtype instance U.Vector Velocity = VVelocity (U.Vector Float)
newtype instance U.MVector s Velocity = MVVelocity (U.MVector s Float)
instance U.Unbox Velocity
instance GM.MVector U.MVector Velocity where
  basicLength (MVVelocity v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVVelocity v) = MVVelocity (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVVelocity a) (MVVelocity b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVVelocity <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVVelocity v) i =
    Velocity <$> GM.basicUnsafeRead v (i * 2) <*> GM.basicUnsafeRead v (i * 2 + 1)
  basicUnsafeWrite (MVVelocity v) i (Velocity x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVVelocity v) = GM.basicInitialize v
instance G.Vector U.Vector Velocity where
  basicLength (VVelocity v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VVelocity v) = VVelocity (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VVelocity v) i =
    Velocity <$> G.basicUnsafeIndexM v (i * 2) <*> G.basicUnsafeIndexM v (i * 2 + 1)
  basicUnsafeFreeze (MVVelocity v) = VVelocity <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VVelocity v) = MVVelocity <$> G.basicUnsafeThaw v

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

-- | @position += velocity * dt@ over every entity that has both. One fused pass
-- over the two sparse sets: no entity list is materialised and no per-entity
-- dictionary is dispatched.
integrate :: Float -> System GameWorld ()
integrate dt =
  eachJoin @GameWorld @Velocity @Position $ \(Velocity vx vy) (Position px py) ->
    Position (px + vx * dt) (py + vy * dt)

-- | Burn down every TTL with a fused in-place map.
tickTtl :: Float -> System GameWorld ()
tickTtl dt = eachInPlace @GameWorld @Ttl $ \(Ttl t) -> Ttl (t - dt)

-- | Despawn expired bullets and dead enemies.
--
-- This is the shape every game needs and few benchmarks exercise. You cannot
-- delete from a store while iterating it: 'delete' swap-removes, so the element
-- moved into the hole would be skipped. Collect first, then delete.
reap :: System GameWorld ()
reap = do
  expired <- collectWhere @GameWorld @Ttl (\(Ttl t) -> t <= 0)
  forM_ expired $ \e -> do
    deleteC @GameWorld @Ttl e
    deleteC @GameWorld @Bullet e
    deleteC @GameWorld @Position e
    deleteC @GameWorld @Velocity e
  maybeDead <- collectWhere @GameWorld @Enemy (\_ -> True)
  dead <- filterM (healthIsZero @GameWorld) maybeDead
  forM_ dead $ \e -> do
    deleteC @GameWorld @Health e
    deleteC @GameWorld @Enemy e
    deleteC @GameWorld @Position e
    deleteC @GameWorld @Velocity e

-- | Every entity whose component satisfies the predicate.
collectWhere
  :: forall w c. (Component w c)
  => (c -> Bool) -> System w [Entity]
collectWhere keep = do
  w <- askWorld
  let ss = focusStore @w @c w
  liftIO $ do
    es <- members ss
    matches <- forM (U.toList es) $ \e -> do
      c <- getComponent ss e
      pure (if keep c then Just (Entity e) else Nothing)
    pure (catMaybes matches)

healthIsZero :: forall w. (Component w Health) => Entity -> System w Bool
healthIsZero e = do
  Health h <- getC @w @Health e
  pure (h <= 0)

-- ------------------------------------------------------------------ spawning

spawnPlayer :: EntityAllocator -> System GameWorld Entity
spawnPlayer alloc =
  spawnWith2 @GameWorld @Position @Velocity alloc (Position 0 0) (Velocity 0 0)

spawnEnemy :: EntityAllocator -> Float -> Float -> System GameWorld Entity
spawnEnemy alloc x y = do
  e <- spawnWith2 @GameWorld @Position @Velocity alloc
         (Position x y) (Velocity (-10) 0)
  insertC @GameWorld @Enemy e (Enemy True)
  insertC @GameWorld @Health e (Health 3)
  pure e

spawnBullet :: EntityAllocator -> Float -> Float -> System GameWorld Entity
spawnBullet alloc x y = do
  e <- spawnWith2 @GameWorld @Position @Velocity alloc
         (Position x y) (Velocity 40 0)
  insertC @GameWorld @Bullet e (Bullet True)
  insertC @GameWorld @Ttl e (Ttl 1.0)
  pure e

-- ----------------------------------------------------------------- main loop

countOf :: forall c. (Component GameWorld c) => GameWorld -> IO Int
countOf = runSystem (count @GameWorld @c)

main :: IO ()
main = do
  w <- newGameWorld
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
  Position px py <- runSystem (getC @GameWorld @Position p) w
  putStrLn ("after:  bullets=" ++ show b1 ++ " enemies=" ++ show e1)
  putStrLn ("player at " ++ show (px, py))
  -- enemies walked left at 10/s for 2s, so the first should be near x = 80
  alive <- runSystem (collectWhere @GameWorld @Enemy (\_ -> True)) w
  case alive of
    (e : _) -> do
      Position ex _ <- runSystem (getC @GameWorld @Position e) w
      putStrLn ("checksum: first enemy x = " ++ show ex
                ++ " (expect about 80)")
    [] -> putStrLn "checksum: no enemies left"
