{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The unified @cmap@: does the library really pick the fast path without the
-- caller choosing?
--
-- The caller writes one plain lambda. If the design works, @addL@ compiles to
-- @addps@ and measures about 0.10 ns/float, while @maxL@ — which has no vector
-- instruction — measures about 0.49. If the dispatch leaked or the vector
-- wrapper were not eliminated, both would be slow.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import Data.List (minimum)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics
import Text.Printf (printf)

import Dynamecs.Component
import Dynamecs.Lane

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
  printf "  %-26s %6.3f ns/float\n" label (t :: Double)
  pure t

main :: IO ()
main = do
  p <- newStore @Position nEntity
  v <- newStore @Velocity nEntity
  fillStore v 1.0
  fillStore p 2.0

  tAdd <- report "cmap (\\a b -> addL a b)" (cmap (\a b -> addL a b) p v)
  tMul <- report "cmap (\\a b -> mulL a b)" (cmap (\a b -> mulL a b) p v)
  tMax <- report "cmap (\\a b -> maxL a b)" (cmap (\a b -> maxL a b) p v)
  tMin <- report "cmap (\\a b -> minL a b)" (cmap (\a b -> minL a b) p v)

  printf "\n  add/max ratio: %.1fx  (should be ~5x if addL vectorised)\n"
    (tMax / tAdd :: Double)
  putStrLn "  maxL has no vector instruction in GHC; it is scalar by necessity."
  printf "  (mul %.3f, min %.3f)\n" tMul tMin
