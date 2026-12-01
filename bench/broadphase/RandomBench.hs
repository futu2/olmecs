{-# LANGUAGE BangPatterns #-}

-- | The @random-access@ scenario: 100000 single-entity reads by id, in a
-- deterministic shuffled order.
--
-- This is the scenario where ECS designs look worst, because reaching one
-- entity's component costs an indirection that bulk iteration amortises away.
-- Compare hecs (14.33 ns/lookup) and a bare array (0.698 ns) in
-- ecs-comparison/results/RESULTS.md.
--
-- dynamecs' sparse set stores @entity -> slot@ directly, so a lookup is two
-- array reads. hecs needs @entity -> archetype@ plus @archetype -> offset@,
-- which is why this is the one bulk-free scenario where a sparse set can win.
module Main (main) where

import Control.Monad (replicateM, replicateM_)
import Data.List (minimum)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Data.Vector.Unboxed.Mutable as UM
import Text.Printf (printf)

import Dynamecs.Store

nEntity, reps, nRuns :: Int
nEntity = 100000
reps = 200
nRuns = 8

timeIt :: IO () -> IO Double
timeIt act = do
  t0 <- Clock.getCurrentTime
  replicateM_ reps act
  t1 <- Clock.getCurrentTime
  pure $ realToFrac (utcTimeToPOSIXSeconds t1 - utcTimeToPOSIXSeconds t0)
       * 1e9 / fromIntegral reps / fromIntegral nEntity

-- | A deterministic shuffle, identical to the Rust drivers' so both read the
-- same ids in the same order.
shuffle :: Int -> IO (UM.IOVector Int)
shuffle n = do
  v <- UM.generate n id
  let go !i !state
        | i <= 0 = pure ()
        | otherwise = do
            let state' = state * 6364136223846793005 + 1442695040888963407
                j = fromIntegral ((state' `div` 2097152) `mod` fromIntegral (i + 1))
            a <- UM.unsafeRead v i
            b <- UM.unsafeRead v j
            UM.unsafeWrite v i b
            UM.unsafeWrite v j a
            go (i - 1) state'
  go (n - 1) 0x5EED
  pure v

main :: IO ()
main = do
  s <- newSparseSet 131072 nEntity :: IO (SparseSet Float)
  -- component value = entity id, so a mis-lookup is detectable
  mapM_ (\e -> insert s e (fromIntegral e)) [0 .. nEntity - 1]
  order <- shuffle nEntity
  printf "entities: %d, deterministic shuffle, %d reps\n" nEntity reps

  -- Accumulate in Double: summing 100000 floats in Float loses
  -- precision (24-bit mantissa), which made the checksum look wrong.
  let lookupAll = do
        let go !i !acc
              | i >= nEntity = pure acc
              | otherwise = do
                  e <- UM.unsafeRead order i
                  v <- getComponent s e
                  go (i + 1) (acc + realToFrac v)
        go 0 (0 :: Double)
  -- verify before timing
  ck <- lookupAll
  printf "  checksum %.0f (expect %.0f)\n" (ck :: Double)
         (fromIntegral (nEntity * (nEntity - 1) `div` 2) :: Double)
  ts <- replicateM nRuns (timeIt (lookupAll >> pure ()))
  printf "  getComponent  %6.3f ns/lookup\n" (minimum ts :: Double)
  putStrLn "  reference: hecs 14.33 ns/lookup, bare array 0.698 ns"
