{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | The @sparse-<pct>@ scenario on the game-facing API.
--
-- This used to be built from 'Dynamecs.BroadPhase' and 'Dynamecs.SimdLanes' with
-- hardcoded component ids: an archetype registry wired up by hand, and a raw
-- @joinSimdN@ kernel called on each matching archetype. No game writes that —
-- it is the storage-engine layer, and its numbers (0.25 ns/visited) were being
-- reported as dynamecs' row next to hecs. That was the benchmark cheating: it
-- measured a kernel the library's users never call.
--
-- This version is the code a user writes: a 'World' declared as a type-level
-- list, entities created with 'spawn'/'insertC', and the update expressed as
-- one 'mapC' join. It is deliberately the same workload as before (10000
-- entities, @hits@ of them with pos+vel, two @f32@ per component) so the row is
-- still comparable to the Rust frameworks — it is just finally measuring the
-- same layer they are.
module Main (main) where

import Control.Monad (forM_, replicateM, replicateM_, when)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)
import System.Environment (getArgs)

import qualified Dynamecs as DW

data Position = Position !Float !Float deriving (Eq, Show, Generic)
data Velocity = Velocity !Float !Float deriving (Eq, Show, Generic)

type World = DW.World '[Position, Velocity]

worldSize, reps, nRuns :: Int
worldSize = 10000
reps = 2000
nRuns = 8

timeIt :: Int -> IO () -> IO Double
timeIt visited act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral visited

-- | @hits@ entities have pos+vel; the rest have pos only. Exactly the shape of
-- the hecs workload, on the sparse-set design.
mkWorld :: Int -> IO World
mkWorld hits = do
  w <- DW.newWorld @World (worldSize * 2) worldSize
  forM_ [0 .. worldSize - 1] $ \i -> do
    e <- DW.runSystem (DW.spawn (Position 0 0)) w
    when (i < hits) $
      DW.runSystem (DW.insertC e (Velocity 1 0.5)) w
  pure w

runPct :: Int -> IO ()
runPct pct = do
  let hits = worldSize * pct `div` 100
  w <- mkWorld hits
  -- The user-facing join: read velocity and position, write position back.
  let step = DW.runSystem
               (DW.mapC (\(Velocity vx vy, Position px py) ->
                           Position (px + vx) (py + vy))) w
  step
  ck <- DW.runSystem (DW.foldC (\acc (Position x _) -> acc + realToFrac x) (0 :: Double)) w
  ts <- replicateM nRuns (timeIt hits step)
  printf "  sparse-%-4d %6.3f ns/visited  (hits=%d, checksum=%.0f)\n"
    pct (minimum ts :: Double) hits ck

main :: IO ()
main = do
  as <- getArgs
  let pcts = case as of
        [] -> [1, 10, 50, 90, 100]
        xs -> map read xs
  putStrLn "dynamecs game API (newWorld/spawn/mapC), 10000 entities, pos+vel query:"
  mapM_ runPct pcts
  putStrLn "  reference (RESULTS.md, hecs 0.11):"
  putStrLn "    sparse-1 0.685  sparse-10 0.493  sparse-50 0.545  sparse-90 0.541  sparse-100 0.532"
