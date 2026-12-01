{-# LANGUAGE BangPatterns #-}

-- | Benchmark for "Dynamecs.SimdArch": the entity-matched, vectorised
-- archetype join.
--
-- This is the storage that is comparable to hecs' @query@: every entity in the
-- archetype has both components, so the join is a dense loop with no lookup.
--
-- Pin the CPU when running this (see README, "How to measure this project"):
-- without pinning the same binary varies by up to 4x.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import Dynamecs.SimdArch

nEntity, reps, nRuns :: Int
nEntity = 1000
reps = 2000
nRuns = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

main :: IO ()
main = do
  a <- newArch2 nEntity
  fillVel2 a (1, 1)
  -- verify before timing
  joinSimd a
  (px, _) <- readPos2 a 0
  (lx, _) <- readPos2 a (nEntity - 1)
  printf "after 1 join: pos[0]=%.1f pos[%d]=%.1f (expect 1,1)\n" px (nEntity - 1) lx
  replicateM_ (reps - 1) (joinSimd a)
  (cx, _) <- readPos2 a 0
  printf "after %d joins: pos[0]=%.1f (expect %d)\n" reps cx (reps :: Int)
  ts <- replicateM nRuns (timeIt (replicateM_ reps (joinSimd a)))
  printf "SimdArch.joinSimd: %.3f ns/visited\n" (minimum ts :: Double)
  printf "reference: hecs 0.11 query 0.516, scalar Arch.forEachPair 1.474\n"
