{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for per-field (SoA) storage derived from @deriving Generic@.
--
-- These check the two things that can silently go wrong in a generic
-- field-split store: writes landing in the wrong field vector, and the derived
-- shape disagreeing with the concrete type (so a read does not round-trip).
module Main (main) where

import Control.Monad
import GHC.Generics (Generic, Rep)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Soa

-- Components the library has never seen, defined here as a user would --------

data Position = Position !Float !Float deriving (Eq, Show, Generic)
data Velocity = Velocity !Float !Float deriving (Eq, Show, Generic)

-- One field, to prove the generic machinery is not hard-wired to pairs.
newtype Temperature = Temperature Double deriving (Eq, Show, Generic)

-- Three fields, to prove associativity of the (:*:) nesting is handled.
data Triple = Triple !Float !Float !Float deriving (Eq, Show, Generic)

-- Helpers -------------------------------------------------------------------

-- | Round-trip every stored component and compare.
roundTrips :: forall c. (Eq c, Show c, Generic c, GFields (Rep c)) => [c] -> IO Bool
roundTrips xs = do
  a <- newSoa (length xs + 1) :: IO (SoaArch c)
  mapM_ (\x -> pushSoa a x) xs
  n <- countSoa a
  got <- mapM (readSoa a) [0 .. n - 1]
  pure (n == length xs && got == xs)

-- Tests ---------------------------------------------------------------------

testRoundTripFloatPair :: IO Bool
testRoundTripFloatPair = roundTrips
  [Position 1 2, Position 0 0, Position (-1.5) 3.25, Position 100 (-100)]

testRoundTripDouble :: IO Bool
testRoundTripDouble = roundTrips
  [Temperature 1, Temperature 0, Temperature (-2.5), Temperature 1e9]

testRoundTripTriple :: IO Bool
testRoundTripTriple = roundTrips
  [Triple 1 2 3, Triple 0 0 0, Triple (-1) (-2) (-3)]

testCount :: IO Bool
testCount = do
  a <- newSoa 16 :: IO (SoaArch Position)
  n0 <- countSoa a
  pushSoa a (Position 1 2)
  pushSoa a (Position 3 4)
  n2 <- countSoa a
  pure (n0 == 0 && n2 == 2)

testJoinAdds :: IO Bool
testJoinAdds = do
  p <- newSoa 4 :: IO (SoaArch Position)
  v <- newSoa 4 :: IO (SoaArch Velocity)
  forM_ [1 .. 3 :: Int] $ \i -> do
    pushSoa p (Position (fromIntegral i) (fromIntegral i * 10))
    pushSoa v (Velocity 1 0.5)
  joinSoa v p (\(Velocity vx vy) (Position px py) -> Position (px + vx) (py + vy))
  got <- mapM (readSoa p) [0 .. 2]
  let want = [Position 2 10.5, Position 3 20.5, Position 4 30.5]
  pure (got == want)

-- | A join must only touch indices below the driving store's count.
testJoinRespectsCount :: IO Bool
testJoinRespectsCount = do
  p <- newSoa 8 :: IO (SoaArch Position)
  v <- newSoa 8 :: IO (SoaArch Velocity)
  forM_ [0 .. 4 :: Int] $ \_ -> pushSoa p (Position 0 0)
  -- only two velocities: the join must stop at 2, leaving p[2..4] alone
  pushSoa v (Velocity 1 1)
  pushSoa v (Velocity 2 2)
  joinSoa v p (\(Velocity vx vy) (Position px py) -> Position (px + vx) (py + vy))
  got <- mapM (readSoa p) [0 .. 4]
  let want = [Position 1 1, Position 2 2, Position 0 0, Position 0 0, Position 0 0]
  pure (got == want)

-- | Property: a join is pointwise addition, over arbitrary inputs.
--
-- Generates one list and pairs it with a second of the same length, rather
-- than filtering two independent lists for equal length (which discards almost
-- everything and starves the generator).
propJoinAdditive :: [(Float, Float)] -> [(Float, Float)] -> Property
propJoinAdditive ps0 vs0 =
  let ps = take 60 ps0
      vs = take (length ps) (vs0 ++ repeat (0, 0))
  in monadicIO $ do
      r <- run $ do
        p <- newSoa 64 :: IO (SoaArch Position)
        v <- newSoa 64 :: IO (SoaArch Velocity)
        forM_ ps $ \(x, y) -> pushSoa p (Position x y)
        forM_ vs $ \(x, y) -> pushSoa v (Velocity x y)
        joinSoa v p (\(Velocity vx vy) (Position px py) -> Position (px + vx) (py + vy))
        mapM (readSoa p) [0 .. length ps - 1]
      let want = zipWith (\(px, py) (vx, vy) -> Position (px + vx) (py + vy)) ps vs
      assert (r == want)

-- | Property: any list of components survives a store/read round trip.
propRoundTrip :: [Float] -> Property
propRoundTrip xs =
  monadicIO $ do
    let ys = take 64 xs
    r <- run $ do
      a <- newSoa (length ys + 1) :: IO (SoaArch Temperature)
      mapM_ (pushSoa a . Temperature . realToFrac) ys
      mapM (readSoa a) [0 .. length ys - 1]
    assert (r == map (Temperature . realToFrac) ys)

main :: IO ()
main = do
  putStrLn "dynamecs SoA (per-field) tests"
  results <- sequence
    [ check "round trip: Position !Float !Float" testRoundTripFloatPair
    , check "round trip: Temperature Double"     testRoundTripDouble
    , check "round trip: Triple (3 fields)"      testRoundTripTriple
    , check "count starts at 0 and tracks pushes" testCount
    , check "join adds velocity to position"      testJoinAdds
    , check "join stops at the driving count"     testJoinRespectsCount
    ]
  putStrLn "dynamecs SoA QuickCheck"
  quickCheck (withMaxSuccess 200 propJoinAdditive)
  quickCheck (withMaxSuccess 200 propRoundTrip)
  if and results then putStrLn "all SoA tests passed" else error "SoA tests failed"
  where
    check name act = do
      ok <- act
      putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
      pure ok
