{-# LANGUAGE BangPatterns #-}

-- | Benchmark for "Dynamecs.Simd": the library's vectorised join, on the real
-- @ecs_bench@ @pos_vel@ workload.
--
-- The kernel and the timing both live in one module, and this binary contains
-- exactly one vectorised loop. That matters: this kernel is sensitive to code
-- placement (see the module docs), and a second vector loop in the same binary
-- has been measured to double the cost.
module Main (main) where

import Control.Monad (forM, forM_, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import Dynamecs.Simd

nEntity, reps, nReps :: Int
nEntity = 1000
reps = 2000
nReps = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

main :: IO ()
main = do
  -- positions and velocities, as separate lane arrays inside Simd2
  p <- newSimd2 nEntity
  v <- newSimd2 nEntity
  setSimd2 v (1, 1)
  -- one warm-up run, then verify the result before timing
  join2 p v
  (px0, _) <- readSimd2 p 0
  (pxN, pyN) <- readSimd2 p (nEntity - 1)
  printf "after 1 run: px[0]=%.1f px[999]=%.1f py[999]=%.1f (expect 1,1,1)\n" px0 pxN pyN
  forM_ [1 .. reps - 1 :: Int] $ \_ -> join2 p v
  (cx, _) <- readSimd2 p 0
  printf "after %d runs: px[0]=%.1f (expect %d)\n" (reps :: Int) cx (reps :: Int)
  -- time fresh runs
  ts <- forM [1 .. nReps] $ \_ -> timeIt (replicateM_ reps (join2 p v))
  printf "dynamecs Simd.join2: %.3f ns/visited\n" (minimum ts :: Double)
  printf "reference: hecs 0.11 query 0.517, scalar GHC loop 0.776\n"
