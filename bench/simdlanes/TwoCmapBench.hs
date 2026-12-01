{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The two entry points, measured.
--
-- 'cmapV' resolves its operator to a concrete vector function before the loop,
-- so the fast path should match the hand-written kernel. 'cmap' takes a
-- component function and must be scalar. If the numbers do not separate by
-- roughly 10x, the dispatch leaked or the vector loop was not emitted.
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

  tAdd <- report "cmapV laneAdd" (cmapV laneAdd p v)
  tMul <- report "cmapV laneMul" (cmapV laneMul p v)
  tMax <- report "cmapV laneMax (no vector instr)" (cmapV laneMax p v)
  tC <- report "cmap (component function)"
    (cmap (\(Velocity x y) (Position a b) -> Position (a+x) (b+y)) p v)

  printf "\n  vector/scalar ratio: %.1fx\n" (tC / tAdd :: Double)
  printf "  add/max ratio:       %.1fx\n" (tAdd / tMax :: Double)
  printf "  (mul %.3f)\n" (tMul :: Double)
