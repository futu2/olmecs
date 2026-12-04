{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | What 'cmapV' costs on two sparse-set stores, on both of the paths it picks.
--
-- 'cmapV' decides the loop itself: when the two dense arrays hold the same
-- entity at every index, it zips them with the vector loop; otherwise it
-- resolves each entity's slot in the destination first. This benchmark measures
-- both, because a number for only one of them says nothing about the other.
--
-- The two cases are built differently on purpose:
--
--   * same order -- both stores filled by 'newStore' and 'fillStore', which is
--     one entity per id in the same order;
--   * different order -- both stores built by insertion, one ascending and one
--     descending, so slot @i@ holds different entities on the two sides.
--
-- A third cost is the order check itself: a linear walk of the two entity
-- arrays, about as expensive as the vector zip it enables. That is why the
-- same-order number is not 'addStore''s 0.17-0.25.
--
-- The mismatched case is expensive for a structural reason, not a missing
-- optimisation: entity pairing forbids the four-adjacent-floats assumption
-- @addps@ rests on, so every lane goes through its own indexed read and write.
-- It was 160x off the aligned loop once; the writing accidents behind most of
-- that gap are fixed (see the docs of "Dynamecs.Component").
--
-- This used to compare against a separate scalar @cmap@ taking a component
-- function; that assumed dense index @i@ meant the same entity on both sides,
-- which a sparse set does not guarantee, so it was removed rather than left as a
-- trap.

module Main (main) where

import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics
import Text.Printf (printf)

import Dynamecs.Component
import qualified Dynamecs.Store as S

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

nEntity, reps, nRuns :: Int
nEntity = 10000
reps = 2000
nRuns = 5

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral (nEntity * 2)

report :: String -> IO () -> IO Double
report label act = do
  act
  t <- minimum <$> replicateM nRuns (timeIt act)
  printf "  %-46s %6.3f ns/float\n" label (t :: Double)
  pure t

-- | Both stores filled the same way: one entity per id, same order.
mkAligned :: IO (Store Position, Store Velocity)
mkAligned = do
  p <- newStore @Position nEntity
  v <- newStore @Velocity nEntity
  fillStore v 1.0
  fillStore p 2.0
  pure (p, v)

-- | Built by insertion, one ascending one descending, so the dense orders
-- disagree at every index.
mkSkewed :: IO (Store Position, Store Velocity)
mkSkewed = do
  p0 <- S.newSparseSet @Position 131072 16
  v0 <- S.newSparseSet @Velocity 131072 16
  forM_ [0 .. nEntity - 1] $ \i ->
    S.insert p0 i (Position (fromIntegral i) 0)
  forM_ [nEntity - 1, nEntity - 2 .. 0] $ \i ->
    S.insert v0 i (Velocity 1.0 0)
  pure (Store p0, Store v0)

main :: IO ()
main = do
  printf "two sparse-set stores, %d two-float entities\n" nEntity

  putStrLn "\n  same dense order (auto-detected, vector zip):"
  (p1, v1) <- mkAligned
  tAddA <- report "cmapV laneAdd" (cmapV laneAdd p1 v1)
  (p1b, v1b) <- mkAligned
  tMaxA <- report "cmapV laneMax (no vector instr, scalar zip)"
    (cmapV laneMax p1b v1b)

  putStrLn "\n  different dense order (paired by entity):"
  (p2, v2) <- mkSkewed
  tAddS <- report "cmapV laneAdd" (cmapV laneAdd p2 v2)
  (p2b, v2b) <- mkSkewed
  tMaxS <- report "cmapV laneMax (no vector instr, scalar)"
    (cmapV laneMax p2b v2b)

  printf "\n  paired/aligned: add %.2fx   max %.2fx\n"
    (tAddS / tAddA :: Double) (tMaxS / tMaxA :: Double)
  putStrLn "  (addStore on the same data is 0.17-0.25 ns/entity; the rest is the"
  putStrLn "   order check, which is what makes the fast path automatic)"
