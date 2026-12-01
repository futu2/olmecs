{-# LANGUAGE BangPatterns #-}

-- | Shape-generic SIMD archetype across component widths.
--
-- Matches the `shapes-*` scenarios in ecs-comparison: same entity count, same
-- hit rate, same two-field add. Compare against hecs' row in
-- ecs-comparison/results/RESULTS.md.
--
-- Pin the CPU; see the README's "How to measure this project".
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import System.Environment (getArgs)

import Dynamecs.SimdLanes

nEntity, reps, nRuns :: Int
nEntity = 1000      -- the matched set: 1000 of 10000, as in ecs_bench
reps = 2000
nRuns = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

runOne :: String -> Int -> IO ()
runOne label lanes = do
  a <- newArchN nEntity lanes
  fillVelN a 1.0
  joinSimdN a
  -- verify before timing
  v0 <- readPosN a 0 0
  vlast <- readPosN a (nEntity - 1) (lanes - 1)
  replicateM_ (reps - 1) (joinSimdN a)
  c0 <- readPosN a 0 0
  printf "  %-8s after 1 join: [0,0]=%.0f [last,last]=%.0f ; after %d: %.0f\n"
    label v0 vlast reps c0
  ts <- replicateM nRuns (timeIt (replicateM_ reps (joinSimdN a)))
  printf "  %-8s %6.3f ns/visited\n" label (minimum ts :: Double)

main :: IO ()
main = do
  as <- getArgs
  let which = case as of (x:_) -> x; _ -> "all"
      want l = which == "all" || which == l
  putStrLn "SimdLanes, 1000 entities, position += velocity:"
  if want "f32x2" then runOne "f32x2" lanes2 else pure ()
  if want "f32x4" then runOne "f32x4" lanes4 else pure ()
  if want "f32x8" then runOne "f32x8" lanes8 else pure ()
  putStrLn "reference (ecs-comparison RESULTS.md, same workload):"
  putStrLn "  hecs 0.11    f32x2 0.481  f32x4 1.015  f32x8 1.265"
