{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | Parallel @cmap@ against serial @cmap@ on the pos_vel workload.
--
-- Run it with the threaded RTS and more than one capability:
--
-- > taskset -c 0-11 cabal run parallel -- +RTS -N12 -RTS
-- > taskset -c 0-11 cabal run parallel -- 4000000 +RTS -N12 -RTS
--
-- Without @-threaded@ / @-N@ every row is serial, which is the honest result:
-- the library cannot create parallelism the RTS does not have.
module Main (main) where

import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Conc (getNumCapabilities)
import GHC.Generics (Generic)
import System.Environment (getArgs)
import Text.Printf (printf)

import qualified Olmecs as O

data Position = Position !Float !Float deriving (Show, Generic)
data Velocity = Velocity !Float !Float deriving (Show, Generic)

type World = O.World '[Position, Velocity]

nRuns :: Int
nRuns = 5

timeIt :: Int -> Int -> IO () -> IO Double
timeIt n reps act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral n

build :: Int -> IO World
build n = do
  w <- O.newWorld @World (n + 1) (n + 1)
  forM_ [0 .. n - 1] $ \_ ->
    O.runSystem (O.spawn (Position 0 0, Velocity 1 0.5)) w
  pure w

step :: O.System World ()
step = O.cmap (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))

stepPar :: Int -> O.System World ()
stepPar k = O.cmapParWith k (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))

measure :: Int -> Int -> O.System World () -> World -> IO Double
measure n reps sys w = do
  let act = O.runSystem sys w
  act
  minimum <$> replicateM nRuns (timeIt n reps act)

main :: IO ()
main = do
  as <- getArgs
  let n = case as of (x : _) -> read x; _ -> 1_000_000
      reps = case drop 1 as of (x : _) -> read x; _ -> 30
  caps <- getNumCapabilities
  w <- build n
  printf "entities: %d, capabilities: %d, reps: %d\n\n" n caps reps
  printf "  %-12s %14s %10s\n" "workers" "ns/entity" "speedup"
  tSerial <- measure n reps step w
  printf "  %-12s %14.3f %10s\n" "serial" tSerial "1.00x"
  forM_ [1, 2, 4, 8, 12] $ \k -> do
    t <- measure n reps (stepPar k) w
    printf "  %-12d %14.3f %9.2fx\n" k t (tSerial / t)
  -- cmapPar 0: the library's own choice (all capabilities).
  tAuto <- measure n reps (stepPar 0) w
  printf "  %-12s %14.3f %9.2fx\n" "auto" tAuto (tSerial / tAuto)
