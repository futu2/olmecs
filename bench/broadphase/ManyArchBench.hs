{-# LANGUAGE BangPatterns #-}

-- | The @many-archetypes@ scenario: 8000 entities over 8 archetypes, a query
-- that touches one component present in all of them.
--
-- A single-archetype benchmark cannot tell an O(1) query from an
-- O(archetypes) one. This can: the query has to be issued against 8 different
-- archetypes and still not lose to hecs (0.264 ns/visited in
-- ecs-comparison/results/RESULTS.md).
--
-- __This goes through the standard interface for the archetype engine:__
-- 'newArchWorld' / 'componentId' / 'addArchetypeTo' / 'compileQuery' /
-- 'runQuery'. It used to build a 'Registry' with 'newRegistry',
-- 'addArchetype', 'compilePlan' and 'runPlan' -- the layer underneath, which a
-- user is not meant to wire up by hand. Those are still reachable, but a
-- scenario benchmark should measure the path the documentation recommends, or
-- its number does not describe the library.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import Dynamecs.BroadPhase (maskOf)
import qualified Dynamecs.SimdLanes as SL
import Dynamecs.World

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

main :: IO ()
main = do
  -- One SIMD archetype per component set, each holding its share of entities.
  archs <- mapM (\_ -> SL.newArchN (nEntity `div` nArch) SL.lanes2) [0 .. nArch - 1]
  mapM_ (\a -> SL.fillVelN a 1.0) archs

  w <- newArchWorld :: IO (ArchWorld SL.ArchN)
  -- Component ids come from the world, not from constants: the world hands out
  -- the next free id and refuses to wrap past 64, which is what stops two
  -- components sharing a mask bit.
  cPos <- componentId w
  cVel <- componentId w
  cTag <- componentId w
  cExact <- componentId w
  mapM_ (\(i, a) -> addArchetypeTo w
                       (maskOf $ cPos : case i `mod` (8 :: Int) of
                          0 -> []
                          1 -> [cVel]
                          2 -> [cTag]
                          3 -> [cVel, cTag]
                          4 -> [cExact]
                          5 -> [cVel, cExact]
                          6 -> [cTag, cExact]
                          _ -> [cVel, cTag, cExact])
                       (nEntity `div` nArch) a)
        (zip [0 ..] archs)

  -- Query for the position component, which all eight archetypes have.
  q <- compileQuery w (maskOf [cPos])
  printf "plan size: %d (expect %d)\n" (querySize q) nArch
  let step = runQuery q SL.joinSimdN
  step
  ts <- replicateM nRuns (timeIt step)
  printf "  many-archetypes: %6.3f ns/visited\n" (minimum ts :: Double)
  putStrLn "  reference: hecs 0.11  0.264 ns/visited"
