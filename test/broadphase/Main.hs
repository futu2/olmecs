{-# LANGUAGE BangPatterns #-}

-- | Tests for "Dynamecs.BroadPhase".
--
-- The property that matters is /mask containment/: a query for components
-- {a, b} must match exactly the archetypes that have both, no matter what else
-- they carry. Getting this wrong sends a query to the wrong archetype and the
-- loop then corrupts data silently, so the tests sweep the subset lattice
-- rather than a few examples.
module Main (main) where

import Control.Monad
import Data.List (sort)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.BroadPhase
import qualified Dynamecs.SimdLanes as SL

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- | Mask arithmetic itself.
testMasks :: IO Bool
testMasks = do
  let a = maskBit 0
      b = maskBit 1
      c = maskBit 2
      ab = maskUnion [a, b]
  pure $
    maskContains ab a
      && maskContains ab b
      && not (maskContains ab c)
      && maskContains (maskUnion [a, b, c]) ab
      && not (maskContains a ab)
      && maskPopCount ab == 2
      && maskPopCount (maskUnion [a, b, c]) == 3
      && maskContains ab maskEmpty            -- everything contains the empty query
      && maskOf [0, 1] == ab
      && maskOf [] == maskEmpty

-- | The registry reports what was added.
testRegistry :: IO Bool
testRegistry = do
  r <- newRegistry :: IO (Registry String)
  addArchetype r (maskOf [0, 1]) 100 "pos+vel"
  addArchetype r (maskOf [0]) 900 "pos"
  addArchetype r (maskOf [0, 1, 2]) 50 "pos+vel+tag"
  n <- registryCount r
  t <- totalEntities r
  pure (n == 3 && t == 1050)

-- | The central property: a query matches exactly the archetypes whose mask is
-- a superset of it.
testQuery :: IO Bool
testQuery = do
  r <- newRegistry :: IO (Registry String)
  addArchetype r (maskOf [0]) 1 "a"
  addArchetype r (maskOf [1]) 1 "b"
  addArchetype r (maskOf [0, 1]) 1 "ab"
  addArchetype r (maskOf [0, 1, 2]) 1 "abc"
  addArchetype r (maskOf [2]) 1 "c"
  r1 <- matching r (maskOf [0])
  r2 <- matching r (maskOf [0, 1])
  r3 <- matching r (maskOf [0, 1, 2])
  r4 <- matching r (maskOf [3])
  r0 <- matching r maskEmpty
  pure $
    sort r1 == sort ["a", "ab", "abc"]
      && sort r2 == sort ["ab", "abc"]
      && sort r3 == sort ["abc"]
      && null r4
      && length r0 == 5      -- empty query matches everything

-- | Many archetypes: the answer must not depend on registration order.
testManyArchetypes :: IO Bool
testManyArchetypes = do
  r <- newRegistry :: IO (Registry Int)
  let masks = [maskOf [i] | i <- [0 .. 7]] ++ [maskOf [i, i + 1] | i <- [0 .. 6]]
  forM_ (zip [0 :: Int ..] masks) $ \(i, m) -> addArchetype r m i (length masks - i)
  hits <- matching r (maskOf [0, 1])
  let wantMask = maskOf [0, 1]
      wantIdx = [i | (i, m) <- zip [0 ..] masks, maskContains m wantMask]
  pure (sort hits == sort (map (length masks -) wantIdx))

-- QuickCheck ---------------------------------------------------------------

-- | For arbitrary component sets, the broad phase returns exactly the
-- archetypes whose set is a superset of the query.
propQueryMatchesSupersets :: [(Int, [Int])] -> [Int] -> Property
propQueryMatchesSupersets ents want0 =
  let want = map (`mod` 8) want0
      norm = map (\(_, cs) -> map (`mod` 8) cs) ents
  in monadicIO $ do
       r <- run (newRegistry :: IO (Registry Int))
       run (forM_ (zip [0 :: Int ..] norm) $ \(i, cs) ->
              addArchetype r (maskOf cs) 1 i)
       got <- run (matching r (maskOf want))
       let wantSet = map (`mod` 8) want
           shouldMatch cs = all (`elem` cs) wantSet
           expect = [i | (i, cs) <- zip [0 ..] norm, shouldMatch cs]
       assert (sort got == sort expect)

-- | Duplicated components in a query must not change the answer (a mask is a
-- set, not a multiset).
propDuplicatesHarmless :: [Int] -> [Int] -> Property
propDuplicatesHarmless query0 _cs0 =
  let query = map (`mod` 6) query0
  in monadicIO $ do
       let a = maskOf query == maskOf (query ++ query)
       assert a

main :: IO ()
main = do
  putStrLn "dynamecs BroadPhase tests"
  results <- sequence
    [ check "mask arithmetic" testMasks
    , check "registry reports what was added" testRegistry
    , check "query matches exactly the supersets" testQuery
    , check "answer independent of registration order" testManyArchetypes
    , check "broad phase + SIMD visit on a fragmented world" testE2e1
    ]
  putStrLn "dynamecs BroadPhase QuickCheck"
  quickCheck (withMaxSuccess 300 propQueryMatchesSupersets)
  quickCheck (withMaxSuccess 300 propDuplicatesHarmless)
  if and results then putStrLn "all BroadPhase tests passed"
  else error "BroadPhase tests failed"

-- End-to-end: broad phase + SIMD visit --------------------------------------

-- | A complete fragmented world: several archetypes with different component
-- sets, and a query that must visit only the matching ones and leave the others
-- untouched.
--
-- This is the shape the `sparse-*` benchmark scenario needs, reduced to a size
-- where every value can be checked by hand.
testE2e1 :: IO Bool
testE2e1 = do
  let compPos = 0 :: Int
      compVel = 1
      compTag = 2
  -- three archetypes: pos+vel (should be visited), pos only (not), pos+vel+tag (visited)
  aPV  <- SL.newArchN 4 SL.lanes2
  aP   <- SL.newArchN 3 SL.lanes2
  aPVT <- SL.newArchN 2 SL.lanes2
  SL.fillVelN aPV 1.0
  SL.fillVelN aP 100.0        -- must stay untouched
  SL.fillVelN aPVT 10.0
  reg <- newRegistry :: IO (Registry (SL.ArchN, String))
  addArchetype reg (maskOf [compPos, compVel]) 4 (aPV, "pos+vel")
  addArchetype reg (maskOf [compPos]) 3 (aP, "pos")
  addArchetype reg (maskOf [compPos, compVel, compTag]) 2 (aPVT, "pos+vel+tag")
  -- query: everything with pos AND vel
  forMatching reg (maskOf [compPos, compVel]) $ \(arch, _) -> SL.joinSimdN arch
  p1 <- SL.readPosN aPV 0 0
  p2 <- SL.readPosN aPVT 0 0
  p3 <- SL.readPosN aP 0 0
  pure (p1 == 1.0 && p2 == 10.0 && p3 == 0.0)
