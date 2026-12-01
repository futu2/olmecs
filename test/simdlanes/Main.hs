{-# LANGUAGE BangPatterns #-}

-- | Tests for "Dynamecs.SimdLanes".
--
-- The point of that module is that the lane count is a runtime value, so the
-- dangerous cases are: lane counts that are not powers of two, entity counts
-- that are not a multiple of the vector width, and the interaction of the two.
-- These tests sweep both.
module Main (main) where

import Control.Monad
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.SimdLanes

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok


-- | Every lane of every entity must have been incremented exactly once.
testAllLanesAllCounts :: IO Bool
testAllLanesAllCounts = and <$> sequence
  [ checkOne lanes n | lanes <- [1, 2, 3, 4, 5, 8, 16], n <- [0, 1, 2, 3, 5, 7, 8, 13] ]
 where
  checkOne :: Int -> Int -> IO Bool
  checkOne lanes n = do
    a <- newArchN n lanes
    fillVelN a 1.0
    joinSimdN a
    vals <- forM [0 .. n - 1] $ \i ->
              forM [0 .. lanes - 1] $ \l -> readPosN a i l
    -- every value must be exactly 1.0
    pure (all (all (== 1.0)) vals)

-- | Repeated joins accumulate, proving the loop covers everything.
testAccumulates :: IO Bool
testAccumulates = and <$> sequence
  [ do
      a <- newArchN n lanes
      fillVelN a 2.0
      replicateM_ 50 (joinSimdN a)
      vals <- forM [0 .. n - 1] $ \i -> forM [0 .. lanes - 1] $ \l -> readPosN a i l
      pure (all (all (== 100.0)) vals)
  | (n, lanes) <- [(1,1),(3,2),(7,3),(9,4),(11,5),(13,8)] ]

-- | Accessors report what was written, at the right index and lane.
testAccessors :: IO Bool
testAccessors = and <$> sequence
  [ do
      a <- newArchN 8 lanes
      forM_ [0 .. 7] $ \i -> forM_ [0 .. lanes - 1] $ \(l :: Int) ->
        writePosN a i l (fromIntegral (i * 100 + l))
      ok <- forM [0 .. 7] $ \i -> forM [0 .. lanes - 1] $ \l -> do
              v <- readPosN a i l
              pure (v == fromIntegral (i * 100 + l))
      pure (and (map and ok))
  | lanes <- [1, 2, 3, 8] ]

testMetadata :: IO Bool
testMetadata = do
  a <- newArchN 17 4
  pure (archNLanes a == 4 && archNCapacity a == 17)

-- | Writing lane l of entity i must not disturb any other (i, l).
testNoCrosstalk :: IO Bool
testNoCrosstalk = and <$> sequence
  [ do
      a <- newArchN 9 lanes
      fillVelN a 1.0
      joinSimdN a                       -- everything becomes 1.0
      writePosN a 4 0 99.0              -- poke one cell
      rest <- forM [0 .. 8] $ \i -> forM [0 .. lanes - 1] $ \l ->
                if i == 4 && l == 0 then pure True
                else do v <- readPosN a i l
                        pure (v == 1.0)
      pure (and (map and rest))
  | lanes <- [1, 2, 3, 4] ]

-- QuickCheck ---------------------------------------------------------------

propRoundTrip :: Float -> NonNegative Int -> NonNegative Int -> Property
propRoundTrip x (NonNegative i0) (NonNegative l0) =
  monadicIO $ do
    a <- run (newArchN 8 4)
    let i = i0 `mod` 8
        l = l0 `mod` 4
    run (writePosN a i l x)
    v <- run (readPosN a i l)
    assert (v == x)

propJoinAdds :: Positive Int -> Positive Int -> Property
propJoinAdds (Positive lanes0) (Positive n0) =
  let lanes = 1 + (lanes0 `mod` 8)
      n = n0 `mod` 16
  in monadicIO $ do
       a <- run (newArchN n lanes)
       run (fillVelN a 3.0)
       run (joinSimdN a)
       vals <- run (forM [0 .. n - 1] $ \i -> forM [0 .. lanes - 1] $ \l -> readPosN a i l)
       assert (all (all (== 3.0)) vals)

-- | @joinSimdRange@ must touch exactly the entities in @[start, end)@.
--
-- This is regression coverage for a real bug. The loop used to round the float
-- count UP to whole 128-bit vectors, relying on the archetype's trailing slack
-- to absorb the overshoot -- but that slack is at the end of the array, so it
-- only covers the final range. For any interior range the overshoot wrote the
-- entity just past @end@. Sequentially that silently double-updated one entity;
-- in parallel (which is what the range API exists for) two workers wrote the
-- same 16 bytes and the boundary entity was advanced twice.
--
-- The old tests only ever exercised @joinSimdN@ over a whole array, where the
-- overshoot lands in slack and is invisible. Hence this sweep over interior
-- ranges, odd lengths, every lane count in use, and a parallel split.
testRangeTouchesExactlyItsOwn :: IO Bool
testRangeTouchesExactlyItsOwn = and <$> sequence
  [ checkOne lanes n s e
  | lanes <- [1, 2, 3, 4, 5, 8]
  , n     <- [1, 2, 3, 5, 8, 13]
  , s     <- [0 .. n - 1]
  , e     <- [s + 1 .. n]
  ]
 where
  checkOne lanes n s e = do
    a <- newArchN n lanes
    fillVelN a 1.0
    joinSimdRange a s e
    vals <- forM [0 .. n - 1] $ \i ->
              forM [0 .. lanes - 1] $ \l -> readPosN a i l
    let touched = [i | (i, vs) <- zip [0 ..] vals, any (/= 0.0) vs]
        want = [s .. e - 1]
    pure (touched == want)

-- | The same, but split across capabilities the way a parallel caller would.
--
-- A wrong range implementation is invisible here when every chunk happens to be
-- an even number of entities; seven chunks over 1000 entities is the smallest
-- arrangement that exposed it.
testParallelSplitIsExact :: IO Bool
testParallelSplitIsExact = and <$> mapM checkCaps [1, 2, 3, 5, 7, 12]
 where
  nEntity = 1000
  checkCaps caps = do
    a <- newArchN nEntity 2
    fillVelN a 1.0
    forM_ (rangesOf nEntity caps) $ \(s, e) -> joinSimdRange a s e
    vals <- forM [0 .. nEntity - 1] $ \i -> readPosN a i 0
    pure (all (== 1.0) vals)

-- | Split @[0, n)@ into @caps@ contiguous ranges, as the parallel benchmark does.
rangesOf :: Int -> Int -> [(Int, Int)]
rangesOf n caps =
  [ (lo, min n (lo + chunk)) | i <- [0 .. caps - 1]
  , let lo = i * chunk
  , lo < n
  ]
 where
  chunk = (n + caps - 1) `div` caps

main :: IO ()
main = do
  putStrLn "dynamecs SimdLanes tests"
  results <- sequence
    [ check "every lane of every entity increments once" testAllLanesAllCounts
    , check "repeated joins accumulate" testAccumulates
    , check "accessors round-trip per (entity, lane)" testAccessors
    , check "metadata reports construction args" testMetadata
    , check "writing one cell does not disturb others" testNoCrosstalk
    , check "joinSimdRange touches exactly [start,end)" testRangeTouchesExactlyItsOwn
    , check "parallel split updates each entity once" testParallelSplitIsExact
    ]
  putStrLn "dynamecs SimdLanes QuickCheck"
  quickCheck (withMaxSuccess 200 propRoundTrip)
  quickCheck (withMaxSuccess 200 propJoinAdds)
  if and results then putStrLn "all SimdLanes tests passed"
  else error "SimdLanes tests failed"
