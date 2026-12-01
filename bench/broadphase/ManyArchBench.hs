{-# LANGUAGE BangPatterns #-}

-- | The @many-archetypes@ scenario: 8000 entities over 8 archetypes, a query
-- that touches one component present in all of them.
--
-- A single-archetype benchmark cannot tell an O(1) query from an
-- O(archetypes) one. This can: the query has to be issued against 8 different
-- archetypes and still not lose to hecs (0.264 ns/visited in
-- ecs-comparison/results/RESULTS.md).
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import Dynamecs.BroadPhase
import qualified Dynamecs.SimdLanes as SL

nEntity, reps, nRuns :: Int
nEntity = 8000
reps = 200
nRuns = 8

nArch :: Int
nArch = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

-- | Component ids. Every archetype has 0 (position); the others vary.
cPos, cVel, cTag, cExact :: Int
cPos = 0
cVel = 1
cTag = 2
cExact = 3

-- | The eight component sets, matching the Rust driver.
archMask :: Int -> Mask
archMask i = maskOf $ cPos : case i of
  0 -> []
  1 -> [cVel]
  2 -> [cTag]
  3 -> [cVel, cTag]
  4 -> [cExact]
  5 -> [cVel, cExact]
  6 -> [cTag, cExact]
  _ -> [cVel, cTag, cExact]

main :: IO ()
main = do
  -- one SIMD archetype per component set, each holding its share of entities
  archs <- mapM (\_ -> SL.newArchN (nEntity `div` nArch) SL.lanes2) [0 .. nArch - 1]
  mapM_ (\a -> SL.fillVelN a 1.0) archs
  reg <- newRegistry :: IO (Registry SL.ArchN)
  mapM_ (\(i, a) -> addArchetype reg (archMask i) (nEntity `div` nArch) a)
        (zip [0 ..] archs)

  -- query for the position component, present in all eight archetypes
  plan <- compilePlan reg (maskOf [cPos])
  printf "plan size: %d (expect %d)\n" (planSize plan) nArch
  let step = runPlan plan SL.joinSimdN
  step
  ts <- replicateM nRuns (timeIt step)
  printf "  many-archetypes: %6.3f ns/visited\n" (minimum ts :: Double)
  putStrLn "  reference: hecs 0.11  0.264 ns/visited"
