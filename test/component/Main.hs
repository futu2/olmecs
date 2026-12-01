{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for "Dynamecs.Component": automatic storage selection.
--
-- Two things are checked.
--
-- First, that the /right/ storage is chosen for each component shape, /and at
-- the right width/. That is a compile-time fact, proved by the type equalities
-- below: if the selection logic changes so that a four-float component gets the
-- sparse path, or gets a two-lane array, this file stops compiling rather than
-- failing at runtime.
--
-- Second, that operations through the unified interface behave like the storage
-- underneath: a SIMD-shaped component round-trips its lanes and a join adds two
-- stores; a sparse-shaped one stores and retrieves a value.
--
-- Every component here is @deriving Generic@, which is required: the shape test
-- reduces through 'Rep', and a type without a 'Generic' instance has no 'Rep',
-- so its 'StorageOf' does not reduce at all. That is a deliberate constraint of
-- the design, documented on 'newStore'.
module Main (main) where

import Control.Monad
import GHC.Generics
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Component
import Dynamecs.Lane (laneAdd, laneSub, laneMul, laneDiv, laneOther)
import qualified Dynamecs.SimdLanes as SL
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import qualified Data.Vector.Unboxed as U

-- ------------------------------------------------------------------ fixtures

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

-- the same shape written with record syntax: must also select SIMD
data Rec = Rec { recX :: !Float, recY :: !Float } deriving (Generic)

-- a four-float component: packed, four lanes
data Wide = Wide !Float !Float !Float !Float deriving (Generic)

-- an eight-float component: packed, eight lanes
data Huge
  = Huge !Float !Float !Float !Float
         !Float !Float !Float !Float
  deriving (Generic)

-- a six-float component: a float record, but not a width FloatLanesOf knows
data Six
  = Six !Float !Float !Float !Float !Float !Float
  deriving (Generic)

-- a three-float component: also a plain float record, also not a supported
-- width. Included because three fields already has a different Rep tree from
-- two, so it exercises the leaf-counting path rather than a special case.
data Three = Three !Float !Float !Float deriving (Generic)

-- a four-field record written with record syntax. Same Rep tree as Wide, but
-- the selectors change the metadata, so it guards the "field metadata is
-- quantified" claim in FloatLanesRep.
data Rec4
  = Rec4 { r4x :: !Float, r4y :: !Float, r4z :: !Float, r4w :: !Float }
  deriving (Generic)

-- four fields with one Float in the middle replaced by Int: same tree shape as
-- Wide, different leaves. Must fall back, because not every leaf is a Float.
data Mixed = Mixed !Float !Float !Int !Float deriving (Generic)

-- a single-field component: no SIMD path either
newtype OneF = OneF Float deriving (Generic, Eq, Show)

newtype instance U.Vector OneF = VOneF (U.Vector Float)
newtype instance U.MVector s OneF = MVOneF (U.MVector s Float)

instance GM.MVector U.MVector OneF where
  basicLength (MVOneF v) = GM.basicLength v
  basicUnsafeSlice i n (MVOneF v) = MVOneF (GM.basicUnsafeSlice i n v)
  basicOverlaps (MVOneF a) (MVOneF b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVOneF <$> GM.basicUnsafeNew n
  basicUnsafeRead (MVOneF v) i = OneF <$> GM.basicUnsafeRead v i
  basicUnsafeWrite (MVOneF v) i (OneF x) = GM.basicUnsafeWrite v i x
  basicInitialize (MVOneF v) = GM.basicInitialize v

instance G.Vector U.Vector OneF where
  basicLength (VOneF v) = G.basicLength v
  basicUnsafeSlice i n (VOneF v) = VOneF (G.basicUnsafeSlice i n v)
  basicUnsafeIndexM (VOneF v) i = OneF <$> G.basicUnsafeIndexM v i
  basicUnsafeFreeze (MVOneF v) = VOneF <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VOneF v) = MVOneF <$> G.basicUnsafeThaw v

instance U.Unbox OneF

-- | A single-field component whose payload is unboxable, used for the sparse
-- tests. 'Unbox' comes from the vector package and is required by the sparse
-- store.
-- | A single-field component whose payload is unboxable, used for the sparse
-- tests. The two instances below are what the vector package needs; the field
-- is the only state, so they are mechanical.
newtype Tagged = Tagged Int deriving (Generic, Eq, Show)

newtype instance U.Vector Tagged = VTagged (U.Vector Int)
newtype instance U.MVector s Tagged = MVTagged (U.MVector s Int)

instance U.Unbox Tagged

instance GM.MVector U.MVector Tagged where
  basicLength (MVTagged v) = GM.basicLength v
  basicUnsafeSlice i n (MVTagged v) = MVTagged (GM.basicUnsafeSlice i n v)
  basicOverlaps (MVTagged a) (MVTagged b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVTagged <$> GM.basicUnsafeNew n
  basicUnsafeRead (MVTagged v) i = Tagged <$> GM.basicUnsafeRead v i
  basicUnsafeWrite (MVTagged v) i (Tagged x) = GM.basicUnsafeWrite v i x
  basicInitialize (MVTagged v) = GM.basicInitialize v

instance G.Vector U.Vector Tagged where
  basicLength (VTagged v) = G.basicLength v
  basicUnsafeSlice i n (VTagged v) = VTagged (G.basicUnsafeSlice i n v)
  basicUnsafeIndexM (VTagged v) i = Tagged <$> G.basicUnsafeIndexM v i
  basicUnsafeFreeze (MVTagged v) = VTagged <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VTagged v) = MVTagged <$> G.basicUnsafeThaw v


unwrap :: Tagged -> Int
unwrap (Tagged x) = x

-- ------------------------------------------------- compile-time selections
--
-- Each is a type equality the compiler must discharge.

_selPos :: StorageOf Position ~ SL.FloatArr Position => ()
_selPos = ()

_selVel :: StorageOf Velocity ~ SL.FloatArr Velocity => ()
_selVel = ()

_selRec :: StorageOf Rec ~ SL.FloatArr Rec => ()
_selRec = ()

-- a four-float record is packed, not sparse. This assertion used to say
-- @SparseArr Wide@; it was true only because newStore hard-coded two lanes.
_selWide :: StorageOf Wide ~ SL.FloatArr Wide => ()
_selWide = ()

-- and it is four lanes wide, not two
_wideLanes :: LanesOf Wide ~ 4 => ()
_wideLanes = ()

_selHuge :: StorageOf Huge ~ SL.FloatArr Huge => ()
_selHuge = ()

_hugeLanes :: LanesOf Huge ~ 8 => ()
_hugeLanes = ()

_posLanes :: LanesOf Position ~ 2 => ()
_posLanes = ()

-- six floats is a plain float record but not a width the packed array supports,
-- so it falls back rather than being padded to eight
_selSix :: StorageOf Six ~ SparseArr Six => ()
_selSix = ()

-- three floats likewise: unsupported width, sparse
_selThree :: StorageOf Three ~ SparseArr Three => ()
_selThree = ()

-- record syntax at four fields still selects the packed path, at four lanes
_selRec4 :: StorageOf Rec4 ~ SL.FloatArr Rec4 => ()
_selRec4 = ()

_rec4Lanes :: LanesOf Rec4 ~ 4 => ()
_rec4Lanes = ()

-- a non-Float leaf anywhere makes the whole record ineligible, even though the
-- tree shape is exactly Wide's
_selMixed :: StorageOf Mixed ~ SparseArr Mixed => ()
_selMixed = ()

_selOneF :: StorageOf OneF ~ SparseArr OneF => ()
_selOneF = ()

_selTagged :: StorageOf Tagged ~ SparseArr Tagged => ()
_selTagged = ()

-- --------------------------------------------------------------------- tests

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

testLanes :: IO Bool
testLanes = do
  p <- newStore @Position 37
  pure (storeLanes p == 2)

testLanesFour :: IO Bool
testLanesFour = do
  w <- newStore @Wide 37
  pure (storeLanes w == 4)

testLanesEight :: IO Bool
testLanesEight = do
  h <- newStore @Huge 37
  pure (storeLanes h == 8)

-- | A four-lane store must keep the four lanes apart: writing lane 3 must not
-- land on lane 0 of the next entity, which is the failure a two-lane stride
-- would produce.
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

-- | The join must cover every lane of a wide component.
testJoinWide :: IO Bool
testJoinWide = do
  let n = 7
  w <- newStore @Wide n
  v <- newStore @Wide n
  fillStore w 1.0
  fillStore v 2.0
  cmapV laneAdd w v
  vals <- forM [0 .. n - 1] $ \i -> forM [0 .. 3] $ \l -> do
            x <- readStore w i l
            pure (x == 3.0)
  pure (and (map and vals))

testJoinHuge :: IO Bool
testJoinHuge = do
  let n = 5
  h <- newStore @Huge n
  g <- newStore @Huge n
  fillStore h 1.0
  fillStore g 2.0
  cmapV laneMul h g
  vals <- forM [0 .. n - 1] $ \i -> forM [0 .. 7] $ \l -> do
            x <- readStore h i l
            pure (x == 2.0)
  pure (and (map and vals))

-- | Capacity is in entities, so a wide store must report the entity count, not
-- the float count.
testWideCapacity :: IO Bool
testWideCapacity = do
  h <- newStore @Huge 12
  c <- storeCapacity h
  pure (c == 12)

-- | Record syntax at four fields must report four lanes, not two. This is the
-- shape a user is most likely to write, and the one whose metadata differs from
-- the positional form.
testRec4Lanes :: IO Bool
testRec4Lanes = do
  r <- newStore @Rec4 9
  pure (storeLanes r == 4)

testRec4RoundTrip :: IO Bool
testRec4RoundTrip = do
  r <- newStore @Rec4 2
  forM_ [0 .. 3] $ \l -> writeStore r 1 l (fromIntegral l + 0.5)
  vals <- forM [0 .. 3] $ \l -> do
            x <- readStore r 1 l
            pure (x == fromIntegral l + 0.5)
  pure (and vals)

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

testJoinInto :: IO Bool
testJoinInto = do
  let n = 10
  p <- newStore @Position n
  v <- newStore @Velocity n
  fillStore v 2.0
  fillStore p 1.0
  cmapV laneAdd p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0, 1 :: Int] $ \l -> readStore p i l
  pure (all (all (== 3.0)) vals)

testJoinSourceIntact :: IO Bool
testJoinSourceIntact = do
  let n = 6
  p <- newStore @Position n
  v <- newStore @Velocity n
  fillStore v 5.0
  fillStore p 0.0
  cmapV laneAdd p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0, 1 :: Int] $ \l -> readStore v i l
  pure (all (all (== 5.0)) vals)

testSparseRoundTrip :: IO Bool
testSparseRoundTrip = do
  s <- newSparseStore @Tagged 128 64
  writeSparseStore s 5 (Tagged 42)
  t <- readSparseStore s 5
  pure (unwrap t == 42)

testSparseMany :: IO Bool
testSparseMany = do
  let n = 50
  s <- newSparseStore @Tagged 256 64
  forM_ [0 .. n - 1] $ \i -> writeSparseStore s i (Tagged i)
  vals <- forM [0 .. n - 1] $ \i -> readSparseStore s i
  pure (vals == [ Tagged i | i <- [0 .. n - 1] ])

testOneFFallsBack :: IO Bool
testOneFFallsBack = do
  s <- newSparseStore @OneF 64 32
  writeSparseStore s 3 (OneF 7.5)
  OneF v <- readSparseStore s 3
  pure (v == 7.5 && storeLanes s == 1)

-- QuickCheck ---------------------------------------------------------------

propSimdRoundTrip :: Float -> Float -> Property
propSimdRoundTrip x y = monadicIO $ do
  p <- run (newStore @Position 4)
  run (writeStore p 2 0 x)
  run (writeStore p 2 1 y)
  a <- run (readStore p 2 0)
  b <- run (readStore p 2 1)
  assert (a == x && b == y)

propSparseRoundTrip :: Float -> Int -> Property
propSparseRoundTrip v i0 = monadicIO $ do
  let i = abs i0 `mod` 100
  s <- run (newSparseStore @Tagged 128 64)
  run (writeSparseStore s i (Tagged (round v)))
  got <- run (readSparseStore s i)
  assert (got == Tagged (round v))

main :: IO ()
main = do
  putStrLn "dynamecs Component tests"
  results <- sequence
    [ check "SIMD-shaped store reports 2 lanes" testLanes
    , check "four-float store reports 4 lanes" testLanesFour
    , check "eight-float store reports 8 lanes" testLanesEight
    , check "four lanes round-trip without aliasing" testFourLaneRoundTrip
    , check "eight lanes round-trip without aliasing" testEightLaneRoundTrip
    , check "join covers all four lanes" testJoinWide
    , check "join covers all eight lanes" testJoinHuge
    , check "wide store capacity counts entities, not floats" testWideCapacity
    , check "record-syntax four-float store reports 4 lanes" testRec4Lanes
    , check "record-syntax four lanes round-trip" testRec4RoundTrip
    , check "lanes round-trip" testRoundTrip
    , check "fill sets every lane" testFill
    , check "cmapV laneAdd adds velocity into position" testJoinInto
    , check "cmapV laneAdd leaves the source untouched" testJoinSourceIntact
    , check "sparse component round-trips" testSparseRoundTrip
    , check "sparse component, many entities" testSparseMany
    , check "one-field component falls back to sparse" testOneFFallsBack
    , check "cmap multiplies (not only addition)" testCmapMul
    , check "cmap takes an arbitrary function" testCmapMax
    , check "cmap result depends on both inputs" testCmapAffine
    , check "cmap leaves the source untouched" testCmapSourceIntact
    , check "transform handles add/sub/mul/div" testTransformOps
    , check "transform falls back for an arbitrary op" testTransformArbitrary
    , check "vector and scalar paths agree" testPathsAgree
    , check "cmap with a lambda uses the scalar path" testNoFalseFire
    ]
  putStrLn "dynamecs Component QuickCheck"
  quickCheck (withMaxSuccess 200 propSimdRoundTrip)
  quickCheck (withMaxSuccess 200 propSparseRoundTrip)
  if and results then putStrLn "all Component tests passed"
  else error "Component tests failed"

-- ---------------------------------------------------------------------------
-- cmap: general transformations
-- ---------------------------------------------------------------------------

-- | @cmap@ with multiplication, to show it is not just addition.
testCmapMul :: IO Bool
testCmapMul = do
  let n = 8
  p <- newStore @Position n
  v <- newStore @Velocity n
  fillStore v 3.0
  fillStore p 2.0
  cmap (\(Velocity vx vy) (Position px py) -> Position (px * vx) (py * vy)) p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0, 1 :: Int] $ \l -> readStore p i l
  pure (all (all (== 6.0)) vals)

-- | @cmap@ with a non-arithmetic operation, to show the function is arbitrary.
testCmapMax :: IO Bool
testCmapMax = do
  let n = 4
  p <- newStore @Position n
  v <- newStore @Velocity n
  fillStore v 10.0
  fillStore p 3.0
  cmap (\(Velocity vx vy) (Position px py) -> Position (max px vx) (max py vy)) p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0, 1 :: Int] $ \l -> readStore p i l
  pure (all (all (== 10.0)) vals)

-- | @cmap@ where the result depends on both inputs non-trivially.
testCmapAffine :: IO Bool
testCmapAffine = do
  let n = 5
  p <- newStore @Position n
  -- velocities differ per entity, so a wrong index shows up
  v <- newStore @Velocity n
  forM_ [0 .. n - 1] $ \i -> do
    writeStore v i 0 (fromIntegral i)
    writeStore v i 1 (fromIntegral (i * 2))
  fillStore p 1.0
  cmap (\(Velocity vx vy) (Position px py) -> Position (px + 2 * vx) (py + 3 * vy)) p v
  vals <- forM [0 .. n - 1] $ \i -> do
            a <- readStore p i 0
            b <- readStore p i 1
            pure (a == 1 + 2 * fromIntegral i && b == 1 + 6 * fromIntegral i)
  pure (and vals)

-- | The source store must be untouched by @cmap@.
testCmapSourceIntact :: IO Bool
testCmapSourceIntact = do
  let n = 4
  p <- newStore @Position n
  v <- newStore @Velocity n
  fillStore v 7.0
  fillStore p 0.0
  cmap (\(Velocity vx vy) (Position _ _) -> Position vx vy) p v
  vals <- forM [0 .. n - 1] $ \i -> forM [0, 1 :: Int] $ \l -> readStore v i l
  pure (all (all (== 7.0)) vals)

-- ---------------------------------------------------------------------------
-- transform: one entry, two paths
-- ---------------------------------------------------------------------------

-- | Each arithmetic operator through the unified entry must compute correctly.
testTransformOps :: IO Bool
testTransformOps = do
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

-- | An operator with no vector instruction must still work through the same
-- entry, taking the scalar path.
testTransformArbitrary :: IO Bool
testTransformArbitrary = do
  p <- newStore @Position 4
  v <- newStore @Velocity 4
  fillStore p 2.0
  fillStore v 9.0
  cmapV (laneOther min) p v
  a <- readStore p 0 0
  pure (a == 2.0)

-- | The vector and scalar paths must agree on the same operation, so that a
-- caller switching between OpAdd and OpOther (+) sees no difference in result.
testPathsAgree :: IO Bool
testPathsAgree = do
  p1 <- newStore @Position 4
  v1 <- newStore @Velocity 4
  fillStore p1 7.0
  fillStore v1 2.5
  cmapV laneAdd p1 v1

  p2 <- newStore @Position 4
  v2 <- newStore @Velocity 4
  fillStore p2 7.0
  fillStore v2 2.5
  cmap (\(Velocity x y) (Position a b) -> Position (a + x) (b + y)) p2 v2

  a <- forM [0, 1 :: Int] $ \l -> readStore p1 0 l
  b <- forM [0, 1 :: Int] $ \l -> readStore p2 0 l
  pure (a == b)

-- scalar path must still give the right answer.
testNoFalseFire :: IO Bool
testNoFalseFire = do
  p <- newStore @Position 8
  v <- newStore @Velocity 8
  fillStore v 3.0
  fillStore p 2.0
  cmap (\(Velocity a b) (Position c d) -> Position (max c a) (max d b)) p v
  x <- readStore p 0 0
  pure (x == 3.0)
