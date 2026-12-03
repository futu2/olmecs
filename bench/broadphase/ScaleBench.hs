{-# LANGUAGE BangPatterns #-}

-- | Does the ordering hold when the working set leaves cache?
--
-- The other scenarios use 10 000 entities, about 80 KB of components, which sits
-- in L2. At 1M entities the arrays are megabytes and every access is a DRAM
-- reference, so the number of instructions per entity matters less than the
-- access pattern. This benchmark sweeps the entity count to find where (or
-- whether) dynamecs' advantage changes.
--
-- __This goes through the standard archetype interface__ ('newArchWorld' /
-- 'componentId' / 'addArchetypeTo' / 'compileQuery' / 'runQuery') rather than
-- the 'Registry' layer underneath it.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import System.Environment (getArgs)

import Dynamecs.BroadPhase (maskOf)
import qualified Dynamecs.SimdLanes as SL
import Dynamecs.World

nRuns :: Int
nRuns = 5

timeIt :: Int -> Int -> IO () -> IO Double
timeIt n reps act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral n

runScale :: Int -> IO ()
runScale n = do
  -- split across two archetypes so the broad phase does real work
  let nPV = n `div` 2
      nP = n - nPV
  aPV <- SL.newArchN nPV SL.lanes2
  aP <- SL.newArchN nP SL.lanes2
  SL.fillVelN aPV 1.0
  SL.fillVelN aP 100.0
  w <- newArchWorld :: IO (ArchWorld SL.ArchN)
  cPos <- componentId w
  cVel <- componentId w
  addArchetypeTo w (maskOf [cPos, cVel]) nPV aPV
  addArchetypeTo w (maskOf [cPos]) nP aP
  q <- compileQuery w (maskOf [cPos, cVel])
  let step = runQuery q SL.joinSimdN
  step
  -- fewer reps at larger n so the run stays short
  let reps = max 20 (min 2000 (200000000 `div` max 1 n))
  ts <- replicateM nRuns (timeIt nPV reps step)
  printf "  n=%-8d reps=%-5d %6.3f ns/visited\n" n reps (minimum ts :: Double)

main :: IO ()
main = do
  as <- getArgs
  let ns = case as of
        [] -> [1000, 10000, 100000, 1000000, 4000000]
        xs -> map read xs
  putStrLn "dynamecs SimdLanes, pos+vel query, sweeping entity count:"
  mapM_ runScale ns
