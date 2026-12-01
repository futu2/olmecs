{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests for "Dynamecs.Simd".
--
-- The SIMD join is a hand-written primop loop, so the things that can silently
-- go wrong are: wrong element count (vectors vs floats), off-by-one in the
-- vector/scalar split, and unaligned access. These tests pin all three down,
-- including counts that are not multiples of four.
module Main (main) where

import Control.Monad
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Simd

-- | Build an array holding a known sequence, so a misplaced write is visible.
fromPairs :: [(Float, Float)] -> IO Simd2
fromPairs xs = do
  v <- newSimd2 (length xs + 1)
  forM_ (zip [0 ..] xs) $ \(i, (x, y)) -> writeSimd2 v i (x, y)
  pure v

toPairs :: Int -> Simd2 -> IO [(Float, Float)]
toPairs n v = mapM (readSimd2 v) [0 .. n - 1]

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- Directed tests ------------------------------------------------------------

testRoundTrip :: IO Bool
testRoundTrip = do
  let xs = [(1, 2), (3, 4), (0, 0), (-1.5, 2.5), (100, -100)]
  v <- fromPairs xs
  got <- toPairs (length xs) v
  pure (got == xs)

testSize :: IO Bool
testSize = do
  v <- newSimd2 7
  pure (simd2Size v == 7)

testSetFill :: IO Bool
testSetFill = do
  v <- newSimd2 5
  setSimd2 v (2, 3)
  got <- toPairs 5 v
  pure (got == replicate 5 (2, 3))

testCopy :: IO Bool
testCopy = do
  let xs = [(fromIntegral i, fromIntegral i * 2) | i <- [0 .. 5 :: Int]]
  src <- fromPairs xs
  dst <- newSimd2 8
  copySimd2 src dst 6
  got <- toPairs 6 dst
  pure (got == xs)

-- The important one: every count from 0 to 12, so both the vector body and the
-- scalar tail are exercised at every possible remainder.
testJoinAllCounts :: IO Bool
testJoinAllCounts = and <$> forM [0 .. 12 :: Int] (\n -> do
  let ps = [(fromIntegral i, fromIntegral i) | i <- [0 .. n - 1]]
      vs = [(10, 100) | _ <- [1 .. n]]
  p <- fromPairs ps
  v <- fromPairs vs
  join2 p v
  got <- toPairs n p
  let want = map (\(x, y) -> (x + 10, y + 100)) ps
  unless (got == want) $
    putStrLn ("    count " ++ show n ++ ": got " ++ show got ++ " want " ++ show want)
  pure (got == want))

-- A join must not touch elements beyond the shorter input.
testJoinBounds :: IO Bool
testJoinBounds = do
  p <- fromPairs [(0, 0), (1, 1), (2, 2), (3, 3), (4, 4)]
  v <- fromPairs [(1, 1), (1, 1)]
  join2 p v
  got <- toPairs 5 p
  pure (got == [(1, 1), (2, 2), (2, 2), (3, 3), (4, 4)])

-- Repeated joins accumulate, so the loop is not silently short-circuiting.
testJoinAccumulates :: IO Bool
testJoinAccumulates = do
  p <- fromPairs (replicate 8 (0, 0))
  v <- fromPairs (replicate 8 (1, 2))
  replicateM_ 100 (join2 p v)
  got <- toPairs 8 p
  pure (got == replicate 8 (100, 200))

-- QuickCheck properties -----------------------------------------------------

-- | Any list round-trips through the store.
propRoundTrip :: [Float] -> Property
propRoundTrip xs =
  let ys = take 64 xs
  in monadicIO $ do
       v <- run (newSimd2 (length ys + 1))
       run (forM_ (zip [0 ..] ys) $ \(i, x) -> writeSimd2 v i (x, x * 2))
       got <- run (toPairs (length ys) v)
       assert (got == [(x, x * 2) | x <- ys])

-- | A join is pointwise addition, for arbitrary data and arbitrary counts.
propJoinAdditive :: [Float] -> [Float] -> Property
propJoinAdditive xs0 ys0 =
  let n = min (length xs0) (length ys0)
      xs = take n xs0
      ys = take n ys0
  in monadicIO $ do
       p <- run (newSimd2 (n + 1))
       v <- run (newSimd2 (n + 1))
       run (forM_ (zip [0 ..] xs) $ \(i, x) -> writeSimd2 p i (x, x + 1))
       run (forM_ (zip [0 ..] ys) $ \(i, y) -> writeSimd2 v i (y, y * 2))
       run (join2 p v)
       got <- run (toPairs n p)
       let want = [ (x + y, (x + 1) + (y * 2)) | (x, y) <- zip xs ys ]
       assert (got == want)

main :: IO ()
main = do
  putStrLn "dynamecs SIMD tests"
  results <- sequence
    [ check "round trip" testRoundTrip
    , check "simd2Size reports capacity" testSize
    , check "setSimd2 fills" testSetFill
    , check "copySimd2 copies" testCopy
    , check "join2 is correct for every count 0..12" testJoinAllCounts
    , check "join2 stops at the shorter input" testJoinBounds
    , check "join2 accumulates over repeated calls" testJoinAccumulates
    , check "joinLane correct for every count 1..9" testJoinLaneCounts
    , check "joinLane accumulates" testJoinLaneAccumulates
    , check "fillSimdLane respects its bound" testFillLaneBounds
    ]
  putStrLn "dynamecs SIMD QuickCheck"
  quickCheck (withMaxSuccess 200 propRoundTrip)
  quickCheck (withMaxSuccess 200 propJoinAdditive)
  if and results
    then putStrLn "all SIMD tests passed"
    else error "SIMD tests failed"

-- Generalised lane API ------------------------------------------------------

-- | joinLane with the V4F tag must produce the same result as a scalar add.

-- Generalised lane API ------------------------------------------------------

-- | joinLane with the V4F tag must add elementwise, for counts that land both
-- on and off a vector boundary (V4F consumes 4 elements per step).
testJoinLaneCounts :: IO Bool
testJoinLaneCounts = and <$> forM [1 .. 9 :: Int] (\n -> do
  let cap = 16 :: Int
  dst <- newSimdLaneArray cap 4
  src <- newSimdLaneArray cap 4
  forM_ [0 .. cap - 1] $ \i -> do
    writeLaneFloat dst i 1
    writeLaneFloat src i 2
  joinLane (Proxy :: Proxy V4F) n dst src
  got <- mapM (readLaneFloat dst) [0 .. n - 1]
  rest <- mapM (readLaneFloat dst) [n .. cap - 1]
  let wantDone = replicate n 3
      wantRest = replicate (cap - n) 1
  unless (got == wantDone) $
    putStrLn ("    n=" ++ show n ++ " got " ++ show got)
  pure (got == wantDone && rest == wantRest))

-- | Two joins over the same count accumulate; three joins give three times.
testJoinLaneAccumulates :: IO Bool
testJoinLaneAccumulates = do
  let n = 8 :: Int
  dst <- newSimdLaneArray n 4
  src <- newSimdLaneArray n 4
  fillSimdLane (Proxy :: Proxy V4F) src n 2.5
  joinLane (Proxy :: Proxy V4F) n dst src
  joinLane (Proxy :: Proxy V4F) n dst src
  joinLane (Proxy :: Proxy V4F) n dst src
  got <- mapM (readLaneFloat dst) [0 .. n - 1]
  pure (got == replicate n 7.5)

-- | fillSimdLane writes the whole array and nothing past it.
testFillLaneBounds :: IO Bool
testFillLaneBounds = do
  let cap = 12 :: Int
      n = 6 :: Int
  a <- newSimdLaneArray cap 4
  fillSimdLane (Proxy :: Proxy V4F) a n 4.0
  front <- mapM (readLaneFloat a) [0 .. n - 1]
  back <- mapM (readLaneFloat a) [n .. cap - 1]
  pure (front == replicate n 4 && back == replicate (cap - n) 0)
