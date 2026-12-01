{-# LANGUAGE BangPatterns #-}
-- | Is 'Simd.join2' doing the same job as hecs' @query@?
--
-- No. 'join2' operates on two arrays of equal length and assumes entity /i/ in
-- one is entity /i/ in the other -- index alignment, no identity check. hecs'
-- @query::<(&mut Pos, &Vel)>@ instead finds every entity that has /both/
-- components and need not align anything.
--
-- This program measures the entity-matched version (Dynamecs.Store's
-- 'forEachJoin', which probes a sparse array by entity id) so the two can be
-- compared like for like. Run with no arguments for all three.
module Main (main) where

import Control.Monad
import Data.List (minimum, sort)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import qualified Data.Vector.Unboxed.Mutable as UM
import System.Environment (getArgs)

import Dynamecs.Simd (Simd2, join2, newSimd2, readSimd2, setSimd2, writeSimd2)
import Dynamecs.Store

nEntity, nPerVel, visited, reps, nRuns :: Int
nEntity = 10000
nPerVel = 10
visited = nEntity `div` nPerVel
reps = 2000
nRuns = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral visited

report :: String -> Double -> IO ()
report label v = printf "  %-34s %.3f ns/visited\n" label (v :: Double)

-- | Index-aligned: two Simd2 arrays of exactly the same length.
benchAligned :: IO Double
benchAligned = do
  px <- newSimd2 visited
  vx <- newSimd2 visited
  setSimd2 vx (1, 1)
  _ <- join2 px vx            -- warm
  ts <- replicateM nRuns (timeIt (replicateM_ reps (join2 px vx)))
  pure (minimum ts)

-- | Entity-matched: 10000 entities with Position, every 10th also with
-- Velocity. Walk the velocity store, probe the position store by entity id.
benchMatched :: IO Double
benchMatched = do
  pos <- newSparseSet 65536 nEntity :: IO (SparseSet (Float, Float))
  vel <- newSparseSet 65536 visited :: IO (SparseSet (Float, Float))
  forM_ [0 .. nEntity - 1] $ \e -> do
    insert pos e (0, 0)
    when (e `mod` nPerVel == 0) $ insert vel e (1, 1)
  let step = forEachJoin vel pos (\(vx, vy) (px, py) -> (px + vx, py + vy))
  step                       -- warm
  ts <- replicateM nRuns (timeIt (replicateM_ reps step))
  pure (minimum ts)

main :: IO ()
main = do
  args <- getArgs
  let want m = null args || m `elem` args
  putStrLn "pos_vel, 1000 of 10000 entities visited, 2000 updates:"
  when (want "aligned") $ do
    v <- benchAligned
    report "Simd.join2 (index-aligned)" v
  when (want "matched") $ do
    v <- benchMatched
    report "Store.forEachJoin (entity-matched)" v
  putStrLn "  hecs 0.11 query (entity-matched)   0.516  [measured separately]"
