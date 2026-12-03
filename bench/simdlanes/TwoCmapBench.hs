{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | What 'cmapV' costs on two sparse-set stores, per operator.
--
-- __Every operator costs about the same here, and that is the correct result.__
-- 'cmapV' on two /stores/ pairs elements by entity: the two dense arrays do not
-- share an order, so a lane is read and written through its own sparse-index
-- lookup. That per-lane indirection is what the loop spends its time on, and no
-- operator can vectorise across it -- @addps@ needs four adjacent floats that
-- are known to belong together, which entity pairing forbids.
--
-- So this benchmark measures the entity-paired path, and the near-1.0x ratios
-- are the finding, not a failure: reaching for a "vector op" here buys nothing.
-- The vector path exists on @Store@'s own arrays ('addStore'), where both sides
-- are known to share an order; the sparse-set pairing path is documented as the
-- slow one, 160x off the aligned case.
--
-- What it is still useful for: it is a regression guard. If pairing ever got
-- faster, or if someone "optimised" an operator into a broken specialised path,
-- these four columns would stop agreeing. It previously compared against a
-- separate scalar @cmap@ taking a component function; that assumed dense index
-- @i@ meant the same entity on both sides, which a sparse set does not
-- guarantee, so it was removed rather than left as a trap.
--
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics
import Text.Printf (printf)

import Dynamecs.Component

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
  printf "  %-30s %6.3f ns/float\n" label (t :: Double)
  pure t

main :: IO ()
main = do
  p <- newStore @Position nEntity
  v <- newStore @Velocity nEntity
  fillStore v 1.0
  fillStore p 2.0

  tAdd <- report "cmapV laneAdd (entity-paired)" (cmapV laneAdd p v)
  tMul <- report "cmapV laneMul (entity-paired)" (cmapV laneMul p v)
  tMax <- report "cmapV laneMax (no vector instr)" (cmapV laneMax p v)
  tS <- report "cmapV laneOther (+) (scalar)"
    (cmapV (laneOther (+)) p v)
  printf "\n  spread across operators (expect ~1.0x: pairing dominates, no op vectorises):\n"
  printf "    add/scalar  %.2fx\n" (tS / tAdd :: Double)
  printf "    add/max     %.2fx\n" (tAdd / tMax :: Double)
  printf "    add/mul     %.2fx\n" (tAdd / tMul :: Double)
  putStrLn "  (the vector path lives on addStore, where both sides share a dense order)"
