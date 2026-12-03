{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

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
--
-- __This benchmark goes through the standard interface:__ a 'World' is built
-- with 'newWorld', entities are created with 'spawn', and each read is a
-- @runSystem (getC e) w@. An earlier version called 'getComponent' on a bare
-- @SparseSet@ instead, which skipped the world, the system monad and the
-- entity handle -- so it measured a layer no user writes against, and its
-- number was not comparable to the reference rows below. The component is a
-- @newtype@ around 'Float' because a store derives its layout from the
-- component's 'Generic' representation; it is one unboxed field, so the layout
-- is still one float per entity.
module Main (main) where

import Control.Monad (forM_, replicateM, replicateM_)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Data.Vector.Unboxed.Mutable as UM
import GHC.Generics (Generic)
import Text.Printf (printf)

import qualified Dynamecs as DW

-- | One unboxed 'Float', so the store layout is exactly one float per entity.
newtype Scalar = Scalar Float deriving (Generic)

-- | The world, declared the way a user declares one: a list of components.
type World = DW.World '[Scalar]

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
  go (n - 1) (0x5EED :: Int)
  pure v

main :: IO ()
main = do
  w <- DW.newWorld @World 131072 nEntity
  -- One entity per id, each carrying its own id as the component value, so a
  -- mis-lookup is detectable. Entity handles are indexed by id so that reading
  -- one by shuffled position is O(1), not a list traversal added to the
  -- measurement; the id is written after the spawn because the allocator
  -- assigns it.
  eids <- UM.new nEntity
  forM_ [0 .. nEntity - 1] $ \i -> do
    e <- DW.runSystem (DW.spawn (Scalar (fromIntegral i))) w
    let eid = DW.unEntity e
    DW.runSystem (DW.setC e (Scalar (fromIntegral eid))) w
    UM.unsafeWrite eids i eid
  order <- shuffle nEntity
  printf "entities: %d, deterministic shuffle, %d reps\n" nEntity reps

  -- Accumulate in Double: summing 100000 floats in Float loses
  -- precision (24-bit mantissa), which made the checksum look wrong.
  let lookupAll = do
        let go !i !acc
              | i >= nEntity = pure acc
              | otherwise = do
                  j <- UM.unsafeRead order i
                  eid <- UM.unsafeRead eids j
                  Scalar v <- DW.runSystem (DW.getC (DW.Entity eid)) w
                  go (i + 1) (acc + realToFrac v)
        go 0 (0 :: Double)
  -- verify before timing
  ck <- lookupAll
  printf "  checksum %.0f (expect %.0f)\n" (ck :: Double)
         (fromIntegral (nEntity * (nEntity - 1) `div` 2) :: Double)
  ts <- replicateM nRuns (timeIt (lookupAll >> pure ()))
  printf "  getC via runSystem  %6.3f ns/lookup\n" (minimum ts :: Double)
  putStrLn "  reference: hecs 14.33 ns/lookup, bare array 0.698 ns"
