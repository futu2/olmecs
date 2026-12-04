{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | The pos_vel workload through the core API only: @newWorld@, @spawnWith@,
-- @insertC@, @mapC@ and @foldC@. Nothing here imports an engine module; if this
-- file compiles, the public API is sufficient to express the benchmark.
--
-- The components are two-field @Float@ records and the system does two adds,
-- matching upstream @lschmierer/ecs_bench@.
module Main (main) where

import Control.Monad (forM_, replicateM_, when)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)

import qualified Dynamecs as DW

data Position = Position !Float !Float deriving (Eq, Show, Generic)
data Velocity = Velocity !Float !Float deriving (Eq, Show, Generic)

type World = DW.World '[Position, Velocity]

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

build :: IO World
build = do
  w <- DW.newWorld @World 65536 nPos
  DW.runSystem
    (forM_ [0 .. nPos - 1] $ \i -> do
        e <- DW.spawnWith (Position 0 0) :: DW.System World DW.Entity
        when (i `mod` nPosPerVel == 0) $ DW.insertC e (Velocity 1 0.5))
    w
  pure w

-- | The physics system: for entities with a Velocity, position += velocity.
step :: DW.System World ()
step = DW.mapC $ \(Velocity vx vy, Position px py) ->
  Position (px + vx) (py + vy)

main :: IO ()
main = do
  w <- build
  DW.runSystem step w
  (t, _) <- timeIt $ DW.runSystem (replicateM_ reps step) w
  -- Read the result back through the public fold, so the loop cannot be elided.
  s <- DW.runSystem
         (DW.foldC (\acc (Position x _) -> acc + realToFrac x) (0 :: Double)) w
  printf "dynamecs sparse pos_vel (2xFloat, 2 adds) %8.1f ns/update  %6.2f ns/visited  (checksum %.0f)\n"
    t (t / fromIntegral visited) s
