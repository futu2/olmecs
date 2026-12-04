{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | The @many-archetypes@ scenario on the game-facing API.
--
-- 8000 entities spread over the same eight component sets hecs uses, with a
-- query that touches @Position@ (present on all of them). hecs' query walks its
-- eight archetypes; dynamecs' sparse set has one @Position@ store, so the same
-- logical query is a single dense sweep. That is a design difference, not a
-- measurement trick — and this file is what a user writes to express it:
-- 'newWorld', 'spawn'/'insertC', and one 'mapC'.
--
-- It previously built a 'Registry' and called 'cmapV' on each matched archetype
-- (a store-level lane kernel), which is why its number looked like the SIMD
-- engines' rather than the game API's.
module Main (main) where

import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)

import qualified Dynamecs as DW

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)
newtype Tag = Tag Int deriving (Generic)
newtype Exact = Exact Bool deriving (Generic)

type World = DW.World '[Position, Velocity, Tag, Exact]

nEntity, nArch, reps, nRuns :: Int
nEntity = 8000
nArch = 8
reps = 200
nRuns = 5

timeIt :: Int -> IO () -> IO Double
timeIt visited act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral visited

build :: IO World
build = do
  w <- DW.newWorld @World (nEntity * 2) nEntity
  forM_ [0 .. nEntity - 1] $ \i ->
    DW.runSystem
      (do e <- DW.spawn (Position 0 0)
          case i `mod` nArch of
            0 -> pure ()
            1 -> DW.insertC e (Velocity 1 0.5)
            2 -> DW.insertC e (Tag 1)
            3 -> DW.insertC e (Velocity 1 0.5) >> DW.insertC e (Tag 1)
            4 -> DW.insertC e (Exact True)
            5 -> DW.insertC e (Velocity 1 0.5) >> DW.insertC e (Exact True)
            6 -> DW.insertC e (Tag 1) >> DW.insertC e (Exact True)
            _ -> do DW.insertC e (Velocity 1 0.5)
                    DW.insertC e (Tag 1)
                    DW.insertC e (Exact True))
      w
  pure w

main :: IO ()
main = do
  w <- build
  -- hecs' query: mutate the one component every archetype has.
  let step = DW.runSystem (DW.mapC (\(Position x y) -> Position (x + 1) y)) w
  step
  ck <- DW.runSystem (DW.foldC (\acc (Position x _) -> acc + realToFrac x) (0 :: Double)) w
  ts <- replicateM nRuns (timeIt nEntity step)
  printf "  mapC one component  %6.3f ns/visited\n" (minimum ts :: Double)
  printf "  checksum: pos[0] = %.1f\n" ck
  putStrLn "  reference (RESULTS.md):"
  putStrLn "    hecs 0.261   shipyard 0.226   bevy 0.600   legion 0.711"
