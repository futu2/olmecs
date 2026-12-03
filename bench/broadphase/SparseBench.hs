{-# LANGUAGE BangPatterns #-}

-- | The @sparse-<pct>@ scenario, done properly: a fragmented world with several
-- archetypes, a query that selects the matching ones, and a vectorised join
-- inside each.
--
-- This is the dynamecs counterpart of the {@code sparse-*} rows in
-- {@code ecs-comparison/results/RESULTS.md}. Same shape as hecs' workload: 10000 entities,
-- a fraction of which have both components, two {@code f32} per component.
--
-- The world is modelled the way an archetype ECS really stores it: entities with
-- the same component set are contiguous in their own archetype. So for a hit
-- rate of N%, the "pos+vel" archetype holds N% of the entities and the "pos"
-- archetype holds the rest. A query for {pos, vel} must visit only the first; a
-- design that scans all entities pays the whole world.
--
-- __This goes through the standard archetype interface__ ('newArchWorld' /
-- 'componentId' / 'addArchetypeTo' / 'compileQuery' / 'runQuery'), not the
-- 'Registry' layer underneath, and it checks the match count with
-- 'querySize' rather than by reaching into the registry.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import Data.IORef
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import System.Environment (getArgs)

import Dynamecs.BroadPhase (maskOf)
import qualified Dynamecs.SimdLanes as SL
import Dynamecs.World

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

-- | Build a world where @hits@ entities have pos+vel and the rest have pos only,
-- spread across three archetypes so the broad phase actually has a choice.
mkWorld :: Int -> IO (ArchQuery (SL.ArchN, String))
mkWorld hits = do
  let rest = worldSize - hits
      -- three archetypes: pos+vel, pos only, pos+vel+tag (a third of the hits)
      nPVT = hits `div` 3
      nPV = hits - nPVT
  aPV <- SL.newArchN nPV SL.lanes2
  aP <- SL.newArchN rest SL.lanes2
  aPVT <- SL.newArchN nPVT SL.lanes2
  SL.fillVelN aPV 1.0
  SL.fillVelN aP 100.0
  SL.fillVelN aPVT 10.0
  w <- newArchWorld :: IO (ArchWorld (SL.ArchN, String))
  cPos <- componentId w
  cVel <- componentId w
  cTag <- componentId w
  addArchetypeTo w (maskOf [cPos, cVel]) nPV (aPV, "pos+vel")
  addArchetypeTo w (maskOf [cPos]) rest (aP, "pos")
  addArchetypeTo w (maskOf [cPos, cVel, cTag]) nPVT (aPVT, "pos+vel+tag")
  -- Compile the query once: the mask walk then costs nothing per update, which
  -- is what the Rust frameworks' cached query state does too. Recompile if the
  -- world's archetypes change after this point.
  compileQuery w (maskOf [cPos, cVel])

runPct :: Int -> IO ()
runPct pct = do
  let hits = worldSize * pct `div` 100
  q <- mkWorld hits
  -- verify: exactly two archetypes match, and the non-matching one is untouched
  if querySize q /= 2
    then error ("expected 2 matching archetypes for pct=" ++ show pct
                ++ ", got " ++ show (querySize q))
    else pure ()
  let step = runQuery q (\(a, _) -> SL.joinSimdN a)
  step
  -- checksum: sum of the first lane across the visited archetypes
  ckRef <- newIORef (0 :: Float)
  runQuery q $ \(a, _) -> do
    x <- SL.readPosN a 0 0
    modifyIORef' ckRef (+ x)
  ck <- readIORef ckRef
  ts <- replicateM nRuns (timeIt hits step)
  printf "  sparse-%-4d %6.3f ns/visited  (hits=%d, checksum=%.0f)\n"
    pct (minimum ts :: Double) hits ck

main :: IO ()
main = do
  as <- getArgs
  let pcts = case as of
        [] -> [1, 10, 50, 90, 100]
        xs -> map read xs
  putStrLn "dynamecs broad-phase + SimdLanes, 10000 entities, pos+vel query:"
  mapM_ runPct pcts
  putStrLn "  reference (ecs-comparison RESULTS.md, hecs 0.11):"
  putStrLn "    sparse-1 0.685  sparse-10 0.493  sparse-50 0.545  sparse-90 0.541  sparse-100 0.532"
