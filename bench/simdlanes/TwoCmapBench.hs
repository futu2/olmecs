{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | What 'cmapV' costs on two sparse-set stores, per operator.
--
-- 'cmapV' on two /stores/ pairs elements by entity: the two dense arrays do not
-- share an order, so a lane is read and written through its own sparse-index
-- lookup. That per-lane indirection is what the loop spends its time on, and no
-- operator can vectorise across it -- @addps@ needs four adjacent floats that
-- are known to belong together, which entity pairing forbids.
--
-- The ratios across operators are therefore expected to stay near 1.0x, with one
-- exception worth knowing: 'laneMax' and 'laneMin' are scalar even on the
-- vectorised path (there is no @maxps@), so they cost visibly more than the four
-- operators that do have an instruction. If one of these columns moves
-- independently of the others, that is the signal to look at.
--
-- The vector path exists on @Store@'s own arrays ('addStore'), where both sides
-- are known to share an order; pairing is the slow one, 13x off the aligned case.
-- It was 160x until two writing accidents were fixed (a missing @INLINE@ on
-- 'cmapV' and two 'readIORef's per entity inside the loop), so the gap is no
-- longer the reason to avoid this path -- correctness is.
--
-- It previously compared against a separate scalar @cmap@ taking a component
-- function; that assumed dense index @i@ meant the same entity on both sides,
-- which a sparse set does not guarantee, so it was removed rather than left as a
-- trap.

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
  printf "\n  spread across operators (near 1.0x: pairing dominates, no op vectorises;\n"
  printf "  max is the exception -- there is no maxps, so it is scalar):\n"
  printf "    add/scalar  %.2fx\n" (tS / tAdd :: Double)
  printf "    add/mul     %.2fx\n" (tAdd / tMul :: Double)
  printf "    max/add     %.2fx\n" (tMax / tAdd :: Double)
  putStrLn "  (the vector path lives on addStore, where both sides share a dense order)"
