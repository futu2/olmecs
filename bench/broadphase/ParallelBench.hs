{-# LANGUAGE BangPatterns #-}

-- | Parallel bulk iteration: does dynamecs' SIMD advantage survive when every
-- core is used?
--
-- The sequential 'SL.joinSimdN' is a flat loop over a contiguous array, so it
-- parallelises trivially: split the entity range into one chunk per capability
-- and run the same vector loop on each. The ranges are disjoint byte ranges in
-- the same arrays, so workers need no synchronisation.
--
-- Workload matches the Rust @parallel-100@ scenario: 1M entities, all with
-- position and velocity — large enough that dispatch is not the whole cost.
--
-- __This is an engine-kernel benchmark, not the game API.__ 'Dynamecs' has no
-- parallel iterator; the loop below calls 'Dynamecs.SimdLanes.joinSimdN' on a bare 'ArchN' and
-- is only reachable by importing "Dynamecs.SimdLanes" yourself. Do not put its
-- number in the same row as a framework's standard query API.
--
-- Run with @+RTS -N@ to give the Haskell runtime more capabilities.
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar
import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import qualified Dynamecs.SimdLanes as SL

nEntity, reps, nRuns :: Int
nEntity = 1000000
reps = 200
nRuns = 5

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

-- | Split @[0, n)@ into @caps@ contiguous ranges.
rangesOf :: Int -> Int -> [(Int, Int)]
rangesOf n caps =
  [ (lo, min n (lo + chunk)) | i <- [0 .. caps - 1]
  , let lo = i * chunk
  , lo < n ]
 where
  chunk = (n + caps - 1) `div` caps

-- | Run the join on @caps@ disjoint ranges in parallel.
--
-- Threads are forked per call. That is deliberate for the measurement below:
-- it is the honest cost of this dispatch strategy, and the numbers show it is
-- what limits the speedup.
parallelJoin :: SL.ArchN -> Int -> IO ()
parallelJoin arch caps = do
  dones <- replicateM (length rs) newEmptyMVar
  forM_ (zip rs dones) $ \(r, d) ->
    forkIO (SL.joinSimdRange arch (fst r) (snd r) >> putMVar d () >> pure ())
  mapM_ takeMVar dones
 where
  rs = rangesOf nEntity caps

main :: IO ()
main = do
  caps <- getNumCapabilities
  arch <- SL.newArchN nEntity SL.lanes2
  SL.fillVelN arch 1.0
  printf "entities %d, capabilities %d\n" nEntity caps

  SL.joinSimdN arch
  tSeq <- minimum <$> replicateM nRuns (timeIt (SL.joinSimdN arch))
  printf "  sequential          %6.3f ns/visited\n" tSeq

  parallelJoin arch caps
  tPar <- minimum <$> replicateM nRuns (timeIt (parallelJoin arch caps))
  printf "  parallel (%2d caps)  %6.3f ns/visited  (%.1fx)\n"
    caps tPar (tSeq / tPar :: Double)

  putStrLn "  reference (ecs-comparison, 1M entities, all cores):"
  putStrLn "    bevy 0.088  rayon baseline 0.226  shipyard 0.483"
