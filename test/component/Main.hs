{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for "Dynamecs.Component": one store, every component shape.
--
-- This file used to test a /choice/: a type family picked a packed SIMD array or
-- a sparse set depending on the component's 'Generic' shape, and the assertions
-- here were type equalities pinning which one each fixture got. That choice is
-- gone -- every component takes the same path now -- so the equalities would
-- have nothing to say.
--
-- What replaced them is the question a single path actually raises: does it
-- behave correctly for shapes that used to take *different* paths? A two-float
-- record, a four-float one, an eight-float one, a mixed @Float/Int/Bool@ record
-- and a single-field marker all go through the same code now, and the tests
-- below check each of them rather than checking which branch was taken.
--
-- The one property that stayed a compile-time assertion is the lane count, and
-- deliberately: it is the width the vector code steps by, so getting it wrong is
-- a memory bug rather than a wrong number.
module Main (main) where

import Control.Monad
import GHC.Generics
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Component
import Dynamecs.Lane (laneAdd, laneSub, laneMul, laneDiv, laneOther)
import qualified Dynamecs.Store as S

-- ------------------------------------------------------------------ fixtures

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)
data Rec = Rec { recX :: !Float, recY :: !Float } deriving (Generic)
data Wide = Wide !Float !Float !Float !Float deriving (Generic)
data Huge
  = Huge !Float !Float !Float !Float
         !Float !Float !Float !Float
  deriving (Generic)
data Six
  = Six !Float !Float !Float !Float !Float !Float
  deriving (Generic)
newtype OneF = OneF Float deriving (Generic)
data Triple = Triple !Float !Float !Float deriving (Generic)
-- A mixed record: same shape as Wide's tree, but not every leaf is a Float.
data Mixed = Mixed !Float !Float !Int !Float deriving (Generic, Eq, Show)

-- ------------------------------------------------- lane counts (compile time)
--
-- A lane count is what the vector loop steps by, so a wrong one is a memory bug,
-- not a wrong answer. These stay as type equalities: the file stops compiling
-- rather than failing at runtime.

_posLanes :: StoreLanes Position ~ 2 => ()
_posLanes = ()

_wideLanes :: StoreLanes Wide ~ 4 => ()
_wideLanes = ()

_hugeLanes :: StoreLanes Huge ~ 8 => ()
_hugeLanes = ()

-- Six is a float record of a width the packed layout does not specialise; it is
-- still stored, it just is not four-lane-aligned.
_sixLanes :: StoreLanes Six ~ 6 => ()
_sixLanes = ()

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- --------------------------------------------------------------------- tests

-- | Every shape gets a store, whatever its width. This is the property that
-- replaced the selection tests: nothing falls back, nothing is refused.
testAllShapesAllocate :: IO Bool
testAllShapesAllocate = do
  p <- newStore @Position 8
  w <- newStore @Wide 8
  h <- newStore @Huge 8
  s <- newStore @Six 8
  o <- newStore @OneF 8
  m <- newStore @Mixed 8
  -- and the lane counts come back as the type-level values, for those that are
  -- all-float
  pure (storeLanes p == 2 && storeLanes w == 4 && storeLanes h == 8
        && storeLanes s == 6 && storeLanes o == 1)

testLanes :: IO Bool
testLanes = do
  p <- newStore @Position 37
  pure (storeLanes p == 2)

testRoundTrip :: IO Bool
testRoundTrip = do
  p <- newStore @Position 16
  writeStore p 0 0 1.5
  writeStore p 0 1 2.5
  a <- readStore p 0 0
  b <- readStore p 0 1
  pure (a == 1.5 && b == 2.5)

testFill :: IO Bool
testFill = do
  v <- newStore @Velocity 8
  fillStore v 3.0
  vals <- forM [0 .. 7] $ \i -> forM [0, 1 :: Int] $ \l -> readStore v i l
  pure (all (all (== 3.0)) vals)

-- | The four-lane round-trip. A wrong stride shows up here at index 1 and
-- beyond; index 0 alone cannot distinguish a stride error.
testFourLaneRoundTrip :: IO Bool
testFourLaneRoundTrip = do
  w <- newStore @Wide 5
  forM_ [0 .. 4] $ \i -> forM_ [0 .. 3] $ \l ->
    writeStore w i l (fromIntegral (i * 10 + l))
  vals <- forM [0 .. 4] $ \i -> forM [0 .. 3] $ \l -> do
            x <- readStore w i l
            pure (x == fromIntegral (i * 10 + l))
  pure (and (map and vals))

testEightLaneRoundTrip :: IO Bool
testEightLaneRoundTrip = do
  h <- newStore @Huge 3
  fillStore h 1.0
  forM_ [0 .. 2] $ \i -> forM_ [0 .. 7] $ \l ->
    writeStore h i l (fromIntegral (i * 100 + l))
  vals <- forM [0 .. 2] $ \i -> forM [0 .. 7] $ \l -> do
            x <- readStore h i l
            pure (x == fromIntegral (i * 100 + l))
  pure (and (map and vals))

-- | A mixed record stores whole values; only its lane view is unavailable.
testMixedWhole :: IO Bool
testMixedWhole = do
  m <- newStore @Mixed 4
  forM_ [0 .. 3] $ \i -> writeComp m i (Mixed (fromIntegral i) 2 (i * 3) 9)
  vals <- forM [0 .. 3] $ \i -> readComp m i
  pure (vals == [ Mixed (fromIntegral i) 2 (i * 3) 9 | i <- [0 .. 3] ])

-- | The fast join, which is what @addStore@ is: two stores in the same dense
-- order, added lane by lane without resolving an entity slot per element.
testAddStore :: IO Bool
testAddStore = do
  let n = 7
  p <- newStore @Wide n
  v <- newStore @Wide n
  fillStore p 1.0
  fillStore v 2.0
  addStore p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0 .. 3] $ \l -> do
            x <- readStore p i l
            pure (x == 3.0)
  pure (and (map and vals))

-- | @cmapV@ pairs by entity, so stores whose dense orders disagree must still
-- combine the right components. This is the case a bare @addps@ -- and the
-- automatic same-order fast path -- would get wrong.
--
-- __The stores have to be built by insertion, not by @newStore@.__ An earlier
-- version of this test used @newStore@ and wrote the values in descending order,
-- believing that produced descending dense indices. It does not: @newStore@
-- preallocates every id, so a later write only overwrites the value in the slot
-- that id already owns. The dense orders were identical, the pairing path was
-- never exercised, and forcing the aligned path on did not fail the test --
-- which is how this was found.
testCmapVByEntity :: IO Bool
testCmapVByEntity = do
  let n = 6
  p0 <- S.newSparseSet @Position 16 8
  v0 <- S.newSparseSet @Velocity 16 8
  forM_ [0 .. n - 1] $ \i -> S.insert p0 i (Position (fromIntegral i) 0)
  -- inserted in reverse, so slot @i@ holds entity @n-1-i@ in this store
  forM_ [0 .. n - 1] $ \i ->
    S.insert v0 (n - 1 - i) (Velocity (fromIntegral (n - 1 - i)) 0)
  let p = Store p0
      v = Store v0
  cmapV laneAdd p v
  -- each entity should have doubled its own value
  vals <- forM [0 .. n - 1] $ \i -> do
            Position x _ <- readComp p i
            pure (x == 2 * fromIntegral i)
  pure (and vals)

testCmapVSkipsAbsent :: IO Bool
testCmapVSkipsAbsent = do
  -- The destination covers ids 0..3; the source has 0..7, so the four iterations
  -- for ids 4..7 hit the branch for an id past the end of the sparse array.
  p <- newStore @OneF 4
  v <- newStore @OneF 8
  forM_ [0 .. 3] $ \i -> writeComp p i (OneF (fromIntegral i))
  forM_ [0 .. 7] $ \i -> writeComp v i (OneF (10 * fromIntegral i))
  -- Deleting entity 2 leaves an in-range id whose slot is -1, which is the
  -- other branch: a loop that trusted the slot would write to slot -1.
  S.delete (storeSS p) 2
  cmapV laneAdd p v
  kept <- forM [0, 1, 3] $ \i -> do
            OneF x <- readComp p i
            pure (x == fromIntegral i + 10 * fromIntegral i)
  pure (and kept)
 where
  storeSS (Store ss) = ss

testOps :: IO Bool
testOps = do
  let cases =
        [ (laneAdd, 5.0, 3.0, 8.0)
        , (laneSub, 5.0, 3.0, 2.0)
        , (laneMul, 5.0, 3.0, 15.0)
        , (laneDiv, 6.0, 3.0, 2.0)
        ]
  results <- forM cases $ \(op, pv, vv, want) -> do
    p <- newStore @Position 4
    v <- newStore @Velocity 4
    fillStore p pv
    fillStore v vv
    cmapV op p v
    a <- readStore p 0 0
    b <- readStore p 0 1
    pure (a == want && b == want)
  pure (and results)

testArbitraryOp :: IO Bool
testArbitraryOp = do
  p <- newStore @Position 4
  v <- newStore @Velocity 4
  fillStore p 2.0
  fillStore v 9.0
  cmapV (laneOther min) p v
  a <- readStore p 0 0
  pure (a == 2.0)


-- | 'cmapV' has a specialised loop for each width from one to four lanes, and
-- a generic tail beyond that. Every branch must apply the operator to every
-- lane of the right component -- a wrong branch would either miss a lane or
-- read the other store's lane with the wrong offset.
testCmapVAllWidths :: IO Bool
testCmapVAllWidths = do
  -- Each lane gets a *distinct* value in each store. Filling every lane with a
  -- constant would let a branch that read the wrong lane pass: 3+4 is 7 no
  -- matter which lane the 3 and the 4 came from. Distinct values make a wrong
  -- lane index show up as a wrong number.
  o <- newStore @OneF 4
  o2 <- newStore @OneF 4
  writeStore o 0 0 3.0
  writeStore o2 0 0 4.0
  cmapV laneAdd o o2
  x1 <- readStore o 0 0

  t <- newStore @Triple 4
  t2 <- newStore @Triple 4
  forM_ [0 .. 2] $ \l -> writeStore t 0 l (fromIntegral l + 10)
  forM_ [0 .. 2] $ \l -> writeStore t2 0 l (fromIntegral l * 100)
  cmapV laneAdd t t2
  ts <- forM [0 .. 2] $ \l -> readStore t 0 l

  w <- newStore @Wide 4
  w2 <- newStore @Wide 4
  forM_ [0 .. 3] $ \l -> writeStore w 0 l (fromIntegral l + 1)
  forM_ [0 .. 3] $ \l -> writeStore w2 0 l (fromIntegral l * 10)
  cmapV laneSub w w2
  ws <- forM [0 .. 3] $ \l -> readStore w 0 l

  s <- newStore @Six 4
  s2 <- newStore @Six 4
  -- Both sides get a non-zero value in every lane: 0/0 is NaN, and NaN == NaN is
  -- false, so a lane holding a division by zero would fail the comparison no
  -- matter what the loop did.
  forM_ [0 .. 5] $ \l -> writeStore s 0 l (fromIntegral ((l + 1) * 7))
  forM_ [0 .. 5] $ \l -> writeStore s2 0 l (fromIntegral (l + 1))
  cmapV laneDiv s s2
  ss <- forM [0 .. 5] $ \l -> readStore s 0 l
  pure ( x1 == 7.0
      && ts == [10, 111, 212]
      && ws == [1, -8, -17, -26]
      && ss == replicate 6 7.0 )

testSizes :: IO Bool
testSizes = do
  p <- newStore @Position 5
  forM_ [0 .. 4] $ \i -> writeComp p i (Position (fromIntegral i) 1)
  n <- storeSize p
  pure (n == 5)

-- QuickCheck ---------------------------------------------------------------

propSimdRoundTrip :: Float -> Float -> Property
propSimdRoundTrip x y = monadicIO $ do
  p <- run (newStore @Position 4)
  run (writeStore p 2 0 x)
  run (writeStore p 2 1 y)
  a <- run (readStore p 2 0)
  b <- run (readStore p 2 1)
  assert (a == x && b == y)

main :: IO ()
main = do
  putStrLn "dynamecs Component tests (one store, every shape)"
  results <- sequence
    [ check "every shape allocates" testAllShapesAllocate
    , check "SIMD-shaped store reports 2 lanes" testLanes
    , check "lanes round-trip" testRoundTrip
    , check "fill sets every lane" testFill
    , check "four lanes round-trip without aliasing" testFourLaneRoundTrip
    , check "eight lanes round-trip without aliasing" testEightLaneRoundTrip
    , check "mixed record round-trips whole values" testMixedWhole
    , check "addStore adds lane-wise" testAddStore
    , check "cmapV pairs by entity, not by index" testCmapVByEntity
    , check "cmapV skips entities the destination does not hold" testCmapVSkipsAbsent
    , check "transform handles add/sub/mul/div" testOps
    , check "transform falls back for an arbitrary op" testArbitraryOp
    , check "transform works at one, three, four and six lanes" testCmapVAllWidths
    , check "storeSize counts entities" testSizes
    ]
  putStrLn "dynamecs Component QuickCheck"
  quickCheck (withMaxSuccess 200 propSimdRoundTrip)
  if and results then putStrLn "all Component tests passed"
  else error "Component tests failed"
