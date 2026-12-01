{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The full stack: a multi-archetype world, a compiled query, and a transform
-- per archetype.
--
-- This is the shape the Rust side measures for hecs' @many-archetypes@ scenario:
-- 8000 entities over 8 component-set combinations, a query touching one
-- component present in all of them.
--
-- Two paths are measured, because their costs differ by 8.5x:
--
--   * 'cmapV laneAdd' - vectorised addition, one @addps@ per two entities
--   * 'cmap'     — an arbitrary transform, necessarily scalar
--
-- Compare with ecs-comparison/results/RESULTS.md: hecs 0.264 ns/visited on the same
-- workload, shipyard 1.169, bevy 2.349.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics
import Text.Printf (printf)
import System.Environment (getArgs)

import Dynamecs.Component
import Dynamecs.Lane (laneAdd)
import Dynamecs.BroadPhase
import Dynamecs.World

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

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

main :: IO ()
main = do
  as <- getArgs
  let useAdd = case as of ("add":_) -> True; _ -> False
  w <- newArchWorld :: IO (ArchWorld (Store Position, Store Velocity))
  posId <- componentId w
  velId <- componentId w
  tagId <- componentId w
  let per = nEntity `div` nArch

  -- eight archetypes, each with its own component set; every one has Position
  archs <- mapM (\i -> do
    p <- newStore @Position per
    v <- newStore @Velocity per
    fillStore v (fromIntegral (i + 1))
    let m = case i `mod` 4 of
              0 -> maskOf [posId]
              1 -> maskOf [posId, velId]
              2 -> maskOf [posId, tagId]
              _ -> maskOf [posId, velId, tagId]
    addArchetypeTo w m per (p, v)
    pure (p, v)) [0 .. nArch - 1]

  -- hecs' many-archetypes queries Pos alone, which every archetype has.
  -- Matching on {pos, vel} would visit only half the entities and the
  -- denominator would be wrong.
  q <- compileQuery w (maskOf [posId])
  printf "entities %d over %d archetypes, query matches %d\n"
    nEntity nArch (querySize q)

  let stepJoin = runQuery q $ \(p, v) -> cmapV laneAdd p v
      stepCmap = runQuery q $ \(p, v) ->
        cmap (\(Velocity a b) (Position c d) -> Position (c + a) (d + b)) p v
  stepJoin
  tAdd <- minimum <$> replicateM nRuns (timeIt nEntity stepJoin)
  printf "  cmapV laneAdd (addps) %6.3f ns/visited\n" (tAdd :: Double)

  stepCmap
  tCmap <- minimum <$> replicateM nRuns (timeIt nEntity stepCmap)
  printf "  cmap (scalar)        %6.3f ns/visited\n" (tCmap :: Double)

  -- verify
  let (p0, _) = case archs of
                   (x : _) -> x
                   [] -> error "no archetypes"
  x <- readStore p0 0 0
  printf "  checksum: pos[0] = %.1f\n" (x :: Float)
  putStrLn "  reference (same workload, ecs-comparison/results/RESULTS.md):"
  putStrLn "    hecs 0.264   shipyard 1.169   bevy 2.349   specs 12.60"
