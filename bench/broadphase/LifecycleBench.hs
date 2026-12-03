{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}

-- | The @lifecycle@ scenario: spawn, despawn, respawn churn.
--
-- Reports nanoseconds per entity in one full cycle, matching the Rust driver so
-- the numbers line up with hecs (36.60 ns/entity/cycle in
-- ecs-comparison/results/RESULTS.md).
--
-- dynamecs' equivalent of "spawn an entity with pos+vel" is to insert into both
-- component stores; "despawn" is to delete from them. That is what the sparse
-- set provides, and it is the honest counterpart to hecs' spawn/despawn.
--
-- __The component is a @newtype@ around 'Float'.__ A component needs a
-- 'Generic' representation for the store to derive a byte layout from, and a
-- bare 'Float' has none, so @SparseSet Float@ stopped compiling when storage
-- moved to the Generic layout. One unboxed field, so the layout -- and the
-- measurement -- is unchanged.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import Data.List (minimum)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)

import Dynamecs.Store

-- | One unboxed 'Float'.
newtype Scalar = Scalar Float deriving (Generic)

nEntity, reps, nRuns :: Int
nEntity = 10000
reps = 20
nRuns = 5

timeIt :: IO a -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  _ <- act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

-- | One full cycle: build a world, despawn the first 10%, respawn 5%.
runCycle :: SparseSet Scalar -> SparseSet Scalar -> IO Int
runCycle pos vel = do
  mapM_ (\e -> insert pos e (Scalar 0)) [0 .. nEntity - 1]
  mapM_ (\e -> insert vel e (Scalar 1)) [0 .. nEntity `div` 2 - 1]
  -- despawn 10%
  mapM_ (\e -> delete pos e >> delete vel e) [0 .. nEntity `div` 10 - 1]
  -- respawn 5%
  mapM_ (\e -> insert pos e (Scalar 0) >> insert vel e (Scalar 2))
        [nEntity .. nEntity + nEntity `div` 20 - 1]
  -- one query so the work is observable
  forEachJoin vel pos (\(Scalar vx) _ -> Scalar vx)
  n <- size pos
  pure n

main :: IO ()
main = do
  pos <- newSparseSet 131072 16384 :: IO (SparseSet Scalar)
  vel <- newSparseSet 131072 16384 :: IO (SparseSet Scalar)
  n <- runCycle pos vel
  printf "one cycle leaves %d entities in the position store\n" n
  ts <- replicateM nRuns (timeIt (replicateM reps (runCycle pos vel)))
  printf "  lifecycle: %6.2f ns/entity/cycle  (ck=%d)\n" (minimum ts :: Double) n
  putStrLn "  reference: hecs 0.11  36.60 ns/entity/cycle"
