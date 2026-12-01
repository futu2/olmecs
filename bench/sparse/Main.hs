{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The pos_vel workload on sparse-set storage.
--
-- The components are two-field @Float@ records and the system does two adds,
-- matching upstream @lschmierer/ecs_bench@ (@struct Position { x: f32, y: f32 }@,
-- @p.0 += v.0; p.1 += v.1@). Using a single @Double@ field here — as this
-- benchmark used to — halves the arithmetic and makes the resulting number
-- incomparable to the Rust frameworks'.
module Main (main) where

import Control.Monad
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import GHC.Generics (Generic)

import Dynamecs

-- Components (hand-written Unbox; no TH) --------------------------------

-- | Two-field component, matching upstream's @struct Position(f32, f32)@.
data Position = Position !Float !Float deriving (Eq, Show)
data Velocity = Velocity !Float !Float deriving (Eq, Show)

newtype instance U.Vector Position = VPosition (U.Vector Float)
newtype instance U.MVector s Position = MVPosition (U.MVector s Float)
instance GM.MVector U.MVector Position where
  basicLength (MVPosition v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVPosition v) = MVPosition (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVPosition a) (MVPosition b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVPosition <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVPosition v) i = do
    x <- GM.basicUnsafeRead v (i * 2)
    y <- GM.basicUnsafeRead v (i * 2 + 1)
    pure (Position x y)
  basicUnsafeWrite (MVPosition v) i (Position x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVPosition v) = GM.basicInitialize v
instance G.Vector U.Vector Position where
  basicUnsafeFreeze (MVPosition v) = VPosition <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VPosition v) = MVPosition <$> G.basicUnsafeThaw v
  basicLength (VPosition v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VPosition v) = VPosition (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VPosition v) i = do
    x <- G.basicUnsafeIndexM v (i * 2)
    y <- G.basicUnsafeIndexM v (i * 2 + 1)
    pure (Position x y)
instance U.Unbox Position

newtype instance U.Vector Velocity = VVelocity (U.Vector Float)
newtype instance U.MVector s Velocity = MVVelocity (U.MVector s Float)
instance GM.MVector U.MVector Velocity where
  basicLength (MVVelocity v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVVelocity v) = MVVelocity (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVVelocity a) (MVVelocity b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVVelocity <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVVelocity v) i = do
    x <- GM.basicUnsafeRead v (i * 2)
    y <- GM.basicUnsafeRead v (i * 2 + 1)
    pure (Velocity x y)
  basicUnsafeWrite (MVVelocity v) i (Velocity x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVVelocity v) = GM.basicInitialize v
instance G.Vector U.Vector Velocity where
  basicUnsafeFreeze (MVVelocity v) = VVelocity <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VVelocity v) = MVVelocity <$> G.basicUnsafeThaw v
  basicLength (VVelocity v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VVelocity v) = VVelocity (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VVelocity v) i = do
    x <- G.basicUnsafeIndexM v (i * 2)
    y <- G.basicUnsafeIndexM v (i * 2 + 1)
    pure (Velocity x y)
instance U.Unbox Velocity

data World = World
  { wPos :: SparseSet Position
  , wVel :: SparseSet Velocity
  }
  deriving (Generic)

nPos, nPosPerVel :: Int
nPos = 10000
nPosPerVel = 10
visited :: Int
visited = nPos `div` nPosPerVel

reps :: Int
reps = 2000

timeIt :: IO a -> IO (Double, a)
timeIt act = do
  u0 <- Clock.getCurrentTime
  r <- act
  u1 <- Clock.getCurrentTime
  let t0 = realToFrac (utcTimeToPOSIXSeconds u0) :: Double
      t1 = realToFrac (utcTimeToPOSIXSeconds u1) :: Double
  pure ((t1 - t0) * 1e9 / fromIntegral reps, r)

build :: IO (World, EntityAllocator)
build = do
  w <- World <$> newSparseSet defaultCapacity nPos
               <*> newSparseSet defaultCapacity visited
  alloc <- newEntityAllocator nPos
  runSystem (forM_ [0 .. nPos - 1] $ \i -> do
      e <- spawnWith alloc (Position 0 0) :: System World Entity
      when (i `mod` nPosPerVel == 0) $ insertC e (Velocity 1 0.5)
    ) w
  pure (w, alloc)

-- | The physics system: for entities with a Velocity, position += velocity.
--
-- Two adds, matching upstream. Note it cannot be a single in-place map over
-- Positions, because only the 1000 entities with a Velocity are updated; the
-- join is what has to be cheap. This is the dynamecs equivalent of hecs'
-- @query::<(&Velocity, &mut Position)>()@.
step :: System World ()
step = eachJoin @World @Velocity @Position $ \(Velocity vx vy) (Position px py) ->
  Position (px + vx) (py + vy)

main :: IO ()
main = do
  (w, _) <- build
  runSystem step w
  (t, _) <- timeIt $ runSystem (replicateM_ reps step) w
  -- Read a value back so the loop cannot be elided.
  ps <- denseComponents (wPos w)
  let f acc (Position x _) = acc + realToFrac x :: Double
      s = G.foldl' f 0 ps
  printf "dynamecs sparse pos_vel (2xFloat, 2 adds) %8.1f ns/update  %6.2f ns/visited  (checksum %.0f)\n"
    t (t / fromIntegral visited) s
