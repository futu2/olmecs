{-# LANGUAGE BangPatterns #-}

-- | How much does the broad phase cost, and does it scale with the number of
-- archetypes?
--
-- This is the part of the @many-archetypes@ scenario that dynamecs controls:
-- given N archetypes, how long does it take to find the ones matching a query?
-- hecs answers the same question with the same mask-and-test structure, so the
-- cost shape is comparable even though hecs' subsequent visit is a different
-- loop.
--
-- __This measures 'Dynamecs.BroadPhase', an engine-internal registry; it is
-- not the game API.__ 'Dynamecs' does not expose a query planner — the game
-- world has one store per component, so there is no archetype set to match.
--
-- Reported as nanoseconds per query and per archetype, so the second column
-- shows whether the test is linear in the number of archetypes.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import System.Environment (getArgs)

import Dynamecs.BroadPhase

nRuns :: Int
nRuns = 8

timeN :: Int -> IO () -> IO Double
timeN reps act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps

-- | @n@ archetypes drawn from a universe of 16 optional components plus one
-- shared component present everywhere. Component ids stay below 64 because a
-- 'Mask' is a single 'Word' (see the module docs) — asking for more would
-- silently drop bits rather than fail.
--
-- The query asks for the shared component plus two optional ones, which in a
-- fragmented world matches a fraction of the archetypes rather than one.
mkRegistry :: Int -> IO (Registry Int, Mask)
mkRegistry n = do
  r <- newRegistry
  forM_ [0 .. n - 1] $ \i -> do
    let opt = [i `mod` 16, (i * 7 + 3) `mod` 16]
    addArchetype r (maskOf (opt ++ [63])) 1000 i
  pure (r, maskOf [63])

runOne :: Int -> IO ()
runOne n0 = do
  -- Keep `n` opaque: with it visible to the simplifier, the 4096 case had the
  -- whole query folded away and measured slower than the 1-archetype case.
  n <- evaluate n0
  (r, want) <- mkRegistry n
  hits <- matching r want
  if null hits
    then error ("expected at least one match for n=" ++ show n)
    else pure ()
  let reps = 2000
  -- The query result must be consumed, or GHC deletes the whole thing. Summing
  -- the matched payloads makes the work observable; without this, a run with
  -- 4096 archetypes measured *faster* than one with 1.
  samples <- replicateM nRuns $ timeN reps $ do
               hs <- matching r want
               _ <- pure (sum hs)
               pure ()
  let ns = minimum samples
  printf "  %6d archetypes: %8.2f ns/query   %6.3f ns/archetype   (%d matches)\n"
    n ns (ns / fromIntegral n) (length hits)

main :: IO ()
main = do
  as <- getArgs
  let picks = case as of
        [] -> [1, 4, 16, 32, 48, 63]
        xs -> map read xs
  putStrLn "BroadPhase.matching, query for {0,1,shared}, exactly 1 match:"
  mapM_ runOne picks
  putStrLn "  (ns/archetype shows whether the test is linear)"
