{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | The @lifecycle@ scenario: spawn, despawn, respawn churn.
--
-- Reports nanoseconds per entity in one full cycle, matching the Rust driver so
-- the numbers line up with hecs (36.60 ns/entity/cycle in
-- ecs-comparison/results/RESULTS.md).
--
-- __This benchmark goes through the standard interface:__ entities are created
-- with 'spawn', destroyed with 'despawn', and reads go through 'getC' in the
-- system monad. An earlier version called 'insert' and 'delete' on bare
-- @SparseSet@s -- so it measured the store layer directly, and missed exactly
-- the parts of a lifecycle that are interesting: the entity allocator handing
-- out ids, 'despawn' walking every store to clear the entity, and returning the
-- id for reuse. Those are the user-visible costs, so they belong in the number.
--
-- One consequence worth stating: after 'despawn' the id goes on the free list,
-- so the "respawn 5%" below reuses ids rather than allocating fresh ones. That
-- is the behaviour the library promises, and this benchmark therefore measures
-- reuse, not growth.
module Main (main) where

import Control.Monad (forM, forM_, replicateM)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Generics (Generic)
import Text.Printf (printf)

import qualified Dynamecs as DW

-- | One unboxed 'Float'; the store layout is one float per entity.
newtype Scalar = Scalar Float deriving (Generic)

-- | A two-component world, so 'spawn' inserts both and 'despawn' must clear
-- both -- which is the work this scenario is about.
type World = DW.World '[Scalar, Player]

-- | A marker, so that only half the entities have a second component.
newtype Player = Player Bool deriving (Generic)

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
-- | One full cycle: spawn 10000 (every other one with a second component),
-- despawn the first 10%, then spawn 5% more.
--
-- Returns how many entities the position store holds at the end, so the caller
-- can check the cycle did what it claims.
--
-- __Each cycle starts from an empty world, and uses a fresh one.__ A world's
-- sparse array is fixed at @newWorld@'s capacity, and spawning past it writes
-- out of bounds, so a loop that kept one world would grow without limit and
-- crash. A fresh world per cycle is also what the reference does: hecs' driver
-- builds a world, churns it, and drops it.
runCycle :: Int -> IO ()
runCycle cap = do
  w <- DW.newWorld @World cap nEntity
  es <- forM [0 .. nEntity - 1] $ \i ->
    DW.runSystem
      (if i `mod` 2 == 0
         then DW.spawn (Scalar (fromIntegral i), Player True)
         else DW.spawn (Scalar (fromIntegral i)))
      w
  -- despawn the first 10%; despawn clears every store the entity is in and
  -- returns its id to the allocator
  forM_ (take (nEntity `div` 10) es) $ \e -> DW.runSystem (DW.despawn e) w
  -- spawn 5% more; these reuse the ids freed above
  forM_ [nEntity .. nEntity + nEntity `div` 20 - 1] $ \i ->
    DW.runSystem (DW.spawn (Scalar (fromIntegral i))) w
  -- one query so the work is observable
  n <- DW.runSystem (DW.foldC (\acc (Scalar _) -> acc + (1 :: Int)) 0) w
  if n == nEntity - nEntity `div` 10 + nEntity `div` 20
    then pure ()
    else error ("lifecycle: unexpected live count " ++ show n)

main :: IO ()
main = do
  let cap = nEntity * 2   -- room for the respawn without hitting the capacity
  runCycle cap
  printf "entities: %d spawned, %d despawned, %d respawned per cycle\n"
    nEntity (nEntity `div` 10) (nEntity `div` 20)
  ts <- replicateM nRuns (timeIt (replicateM reps (runCycle cap)))
  printf "  lifecycle: %6.2f ns/entity/cycle\n" (minimum ts :: Double)
  putStrLn "  reference: hecs 0.11  36.60 ns/entity/cycle"
