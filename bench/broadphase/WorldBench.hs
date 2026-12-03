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
-- Both paths run through 'cmapV', which pairs elements by entity (the two dense
-- orders need not agree), so no operator vectorises here. An earlier version
-- compared against a separate scalar @cmap@ and printed an "8.5x" difference;
-- that function assumed dense index @i@ meant the same entity on both sides,
-- which a sparse set does not guarantee, so it was removed. The measured spread
-- between the two columns below is now ~1.0x, and that is the honest result.
--
-- __The ~28 ns below is the entity-paired path, not the aligned one.__ The
-- archetype arrays here do not share a dense order, so cmapV resolves each
-- entity's slot per element; this is the documented slow path. For the same
-- 8000-over-8 workload on the aligned path, see the many-archetypes benchmark,
-- which reaches it through joinSimdN and measures ~0.185 ns/visited.
--
-- That is why this row is not comparable to hecs 0.264: it is measuring pairing
-- overhead, and the reference is not. Read it as the cost of the worst case.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics
import Text.Printf (printf)

import Dynamecs.Component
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
  -- Both paths go through 'cmapV', so the entity-pairing cost is identical in
  -- the two columns and cancels out; the only difference is whether the
  -- operator has a vector instruction. The old scalar path was a separate
  -- @cmap@ taking a component function, but that assumed dense index i meant
  -- the same entity on both sides -- which a sparse set does not guarantee --
  -- so it was removed rather than left as a trap.
  let stepJoin = runQuery q $ \(p, v) -> cmapV laneAdd p v
      stepScalar = runQuery q $ \(p, v) -> cmapV (laneOther (+)) p v
  stepJoin
  tAdd <- minimum <$> replicateM nRuns (timeIt nEntity stepJoin)
  printf "  cmapV laneAdd   %6.3f ns/visited\n" (tAdd :: Double)

  stepScalar
  tScalar <- minimum <$> replicateM nRuns (timeIt nEntity stepScalar)
  printf "  cmapV laneOther %6.3f ns/visited\n" (tScalar :: Double)

  -- verify
  let (p0, _) = case archs of
                   (x : _) -> x
                   [] -> error "no archetypes"
  x <- readStore p0 0 0
  printf "  checksum: pos[0] = %.1f\n" (x :: Float)
  putStrLn "  reference (same workload, ecs-comparison/results/RESULTS.md):"
  putStrLn "    hecs 0.264   shipyard 1.169   bevy 2.349   specs 12.60"
