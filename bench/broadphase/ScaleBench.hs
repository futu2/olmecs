{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | Entity-count scaling on the game-facing API.
--
-- The old version called 'Dynamecs.SimdLanes.joinSimdN' on a raw 'ArchN'. This
-- one builds a 'World' with 'newWorld', spawns @n@ entities, and times the
-- 'mapC' join a user would write. Same sweep, same per-entity normalisation.
module Main (main) where

import Control.Monad (forM_, replicateM)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)

import qualified Dynamecs as DW

data Position = Position !Float !Float deriving (Eq, Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

type World = DW.World '[Position, Velocity]

nRuns :: Int
nRuns = 5

repsFor :: Int -> Int
repsFor n = max 20 (min 2000 (200_000_000 `div` max 1 n))

timeIt :: Int -> Int -> IO () -> IO Double
timeIt n reps act = do
  t0 <- Clock.getCurrentTime
  let loop !i | i >= reps = pure ()
               | otherwise = act >> loop (i + 1)
  loop 0
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral n

runOne :: Int -> IO Double
runOne n = do
  let reps = repsFor n
  w <- DW.newWorld @World n n
  forM_ [0 .. n - 1] $ \_ ->
    DW.runSystem (DW.spawn (Position 0 0, Velocity 1 0.5)) w
  let act = DW.runSystem
              (DW.mapC (\(Velocity vx vy, Position px py) ->
                          Position (px + vx) (py + vy))) w
  -- warm up, and verify the join actually ran
  act
  p0 <- DW.runSystem (DW.getC (DW.Entity 0)) w
  if p0 == Position 1 0.5 then pure () else error "scale: warm-up join did nothing"
  ts <- replicateM nRuns (timeIt n reps act)
  pure (minimum ts)

main :: IO ()
main = do
  putStrLn "dynamecs game API, position += velocity, per-entity cost across sizes:"
  putStrLn ""
  printf "  %-10s %12s %10s\n" "entities" "ns/entity" "reps"
  mapM_
    ( \n -> do
        t <- runOne n
        printf "  %-10d %12.3f %10d\n" n (t :: Double) (repsFor n)
    )
    [1000, 10_000, 100_000, 1_000_000, 4_000_000, 16_000_000, 32_000_000, 64_000_000]
  putStrLn ""
  putStrLn "  A rising line at the largest sizes means the working set has left"
  putStrLn "  the cache and the benchmark is measuring memory, not the engine."
