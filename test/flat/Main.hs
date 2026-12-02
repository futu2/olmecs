{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for "Dynamecs.Flat": stores that need no instances at all.
--
-- The claim being tested is that a component gets a store from `deriving
-- Generic` alone -- no Unbox, no Eq, no Show. Every fixture below therefore has
-- exactly one deriving clause, and the file not compiling is itself part of the
-- test.
--
-- The dangerous behaviour is the offset arithmetic. A byte-vs-float unit mix-up
-- makes entity 0 correct and every other entity wrong, so every check reads back
-- from a non-zero index as well as index 0.
module Main (main) where

import Control.Monad (forM, forM_)
import GHC.Generics (Generic)
import Text.Printf (printf)

import Dynamecs.Flat

-- ------------------------------------------------------------------ fixtures
--
-- Note the deriving clauses: (Generic) and nothing else.

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)
data Wide = Wide !Float !Float !Float !Float deriving (Generic)
newtype Single = Single Float deriving (Generic)

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- | A component's width is its float count.
testSizes :: IO Bool
testSizes = do
  check "Position is 2 floats" (compSize @Position == 2)
  check "Velocity is 2 floats" (compSize @Velocity == 2)
  check "Wide is 4 floats" (compSize @Wide == 4)
  check "Single is 1 float" (compSize @Single == 1)

-- | Reading back an element at a non-zero index is what catches an offset unit
-- error; index 0 cannot, because there the byte and float offsets coincide.
testRoundTrip :: IO Bool
testRoundTrip = do
  let n = 4096
  s <- newFlatStore @Position n
  forM_ [0, 1, 2, 100, n `div` 2, n - 1] $ \i ->
    writeFlat s i (Position (fromIntegral i) (fromIntegral i * 2))
  got <- forM [0, 1, 2, 100, n `div` 2, n - 1] $ \i -> do
           Position x y <- readFlat s i
           pure (x == fromIntegral i && y == fromIntegral (i * 2))
  check "round-trips at non-zero indices up to 4095" (and got)

-- | Writing one entity must not disturb its neighbours, which is what a wrong
-- stride would do. Compared field by field: the fixtures deliberately have no
-- Eq instance, because needing one would undercut the point of the module.
testNoAliasing :: IO Bool
testNoAliasing = do
  s <- newFlatStore @Wide 8
  forM_ [0 .. 7 :: Int] $ \i ->
    writeFlat s i (Wide (fromIntegral i) 10 20 (fromIntegral i * 100))
  ws <- forM [0 .. 7 :: Int] $ \i -> readFlat @Wide s i
  let same (Wide a b c d) i = a == fromIntegral i && b == 10 && c == 20
                              && d == fromIntegral (i * 100)
  check "interleaved writes do not bleed across entities"
    (and (zipWith same ws [0 .. 7 :: Int]))

-- | The join adds element-wise over two *different* component types of the same
-- width -- the case the module exists for.
testAddDifferentTypes :: IO Bool
testAddDifferentTypes = do
  let n = 1000
  p <- newFlatStore @Position n
  v <- newFlatStore @Velocity n
  forM_ [0 .. n - 1] $ \i -> do
    writeFlat p i (Position (fromIntegral i) 0)
    writeFlat v i (Velocity 1 2)
  addFlat p v
  ok <- forM [0, 1, n `div` 2, n - 1] $ \i -> do
          Position x y <- readFlat p i
          pure (x == fromIntegral i + 1 && y == 2)
  check "addFlat over Position += Velocity" (and ok)

testFill :: IO Bool
testFill = do
  v <- newFlatStore @Position 100
  fillFlat v 3.5
  vals <- forM [0, 37, 99] $ \i -> readFlat @Position v i
  let is35 (Position x y) = x == 3.5 && y == 3.5
  check "fillFlat sets every component" (all is35 vals)

main :: IO ()
main = do
  putStrLn "dynamecs Flat tests (no Unbox instances anywhere)"
  results <- sequence
    [ testSizes
    , testRoundTrip
    , testNoAliasing
    , testAddDifferentTypes
    , testFill
    ]
  if and results then putStrLn "all Flat tests passed"
  else error "Flat tests failed"
