{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for "Dynamecs.World": archetype selection and per-archetype
-- transforms.
--
-- The dangerous behaviour here is selecting the /wrong/ set of archetypes: a
-- query that misses one silently does half the work, and a query that includes
-- an extra one corrupts a component set that should not have been touched. So
-- the tests use archetypes with distinct, checkable values rather than uniform
-- fills.
module Main (main) where

import Control.Monad
import GHC.Generics
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Component
import Dynamecs.Lane (laneAdd)
import Dynamecs.BroadPhase (maskOf)
import Dynamecs.World

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- | Component ids are allocated in order and do not repeat.
testIds :: IO Bool
testIds = do
  w <- newArchWorld :: IO (ArchWorld ())
  a <- componentId w
  b <- componentId w
  c <- componentId w
  pure (a == 0 && b == 1 && c == 2)

-- | A query whose mask no archetype satisfies selects nothing.
testNoMatch :: IO Bool
testNoMatch = do
  w <- newArchWorld :: IO (ArchWorld (Store Position, Store Velocity))
  p <- newStore @Position 4
  v <- newStore @Velocity 4
  addArchetypeTo w (maskOf [0]) 4 (p, v)
  q <- compileQuery w (maskOf [0, 1])
  pure (querySize q == 0)

-- | A query matches exactly the supersets of its mask.
testSelection :: IO Bool
testSelection = do
  w <- newArchWorld :: IO (ArchWorld Int)
  addArchetypeTo w (maskOf [0]) 1 0            -- pos only
  addArchetypeTo w (maskOf [0, 1]) 1 1         -- pos + vel
  addArchetypeTo w (maskOf [0, 1, 2]) 1 2      -- all three
  addArchetypeTo w (maskOf [1]) 1 3            -- vel only
  q0 <- compileQuery w (maskOf [0])
  q01 <- compileQuery w (maskOf [0, 1])
  q2 <- compileQuery w (maskOf [2])
  pure (querySize q0 == 3 && querySize q01 == 2 && querySize q2 == 1)

-- | Every archetype the query selects gets transformed, and no other does.
testTransformSelection :: IO Bool
testTransformSelection = do
  w <- newArchWorld :: IO (ArchWorld (Store Position, Store Velocity))
  -- archetype A: pos + vel, velocity 10
  pa <- newStore @Position 4
  va <- newStore @Velocity 4
  fillStore va 10.0
  addArchetypeTo w (maskOf [0, 1]) 4 (pa, va)
  -- archetype B: pos only, must NOT be touched
  pb <- newStore @Position 4
  vb <- newStore @Velocity 4
  fillStore vb 99.0
  addArchetypeTo w (maskOf [0]) 4 (pb, vb)

  q <- compileQuery w (maskOf [0, 1])
  runQuery q $ \(p, v) ->
    cmap (\(Velocity a b) (Position c d) -> Position (c + a) (d + b)) p v

  a <- readStore pa 0 0
  b <- readStore pb 0 0
  pure (a == 10.0 && b == 0.0)

-- | Two archetypes with the same mask both get visited.
testSameMask :: IO Bool
testSameMask = do
  w <- newArchWorld :: IO (ArchWorld (Store Position, Store Velocity))
  p1 <- newStore @Position 2
  v1 <- newStore @Velocity 2
  fillStore v1 3.0
  addArchetypeTo w (maskOf [0, 1]) 2 (p1, v1)
  p2 <- newStore @Position 2
  v2 <- newStore @Velocity 2
  fillStore v2 5.0
  addArchetypeTo w (maskOf [0, 1]) 2 (p2, v2)

  q <- compileQuery w (maskOf [0, 1])
  runQuery q $ \(p, v) -> cmapV laneAdd p v
  a <- readStore p1 0 0
  b <- readStore p2 0 0
  pure (querySize q == 2 && a == 3.0 && b == 5.0)

-- | A plan is a snapshot: registering afterwards does not change it.
testPlanIsSnapshot :: IO Bool
testPlanIsSnapshot = do
  w <- newArchWorld :: IO (ArchWorld (Store Position, Store Velocity))
  p <- newStore @Position 2
  v <- newStore @Velocity 2
  addArchetypeTo w (maskOf [0, 1]) 2 (p, v)
  q <- compileQuery w (maskOf [0, 1])
  -- register another matching archetype *after* compiling
  p2 <- newStore @Position 2
  v2 <- newStore @Velocity 2
  addArchetypeTo w (maskOf [0, 1]) 2 (p2, v2)
  pure (querySize q == 1)

propSelectionIsSuperset :: [(Int, [Int])] -> [Int] -> Property
propSelectionIsSuperset archs0 want0 =
  let archs = [ (i, map (`mod` 6) cs) | (i, cs) <- archs0 ]
      want = map (`mod` 6) want0
  in monadicIO $ do
       w <- run (newArchWorld :: IO (ArchWorld Int))
       run (forM_ archs $ \(i, cs) -> addArchetypeTo w (maskOf cs) 1 i)
       q <- run (compileQuery w (maskOf want))
       let expect = length [ () | (_, cs) <- archs, all (`elem` cs) want ]
       assert (querySize q == expect)

main :: IO ()
main = do
  putStrLn "dynamecs World tests"
  results <- sequence
    [ check "component ids are sequential" testIds
    , check "a query with no matching archetype selects nothing" testNoMatch
    , check "a query matches exactly the supersets" testSelection
    , check "only selected archetypes are transformed" testTransformSelection
    , check "two archetypes with the same mask are both visited" testSameMask
    , check "a compiled plan is a snapshot" testPlanIsSnapshot
    ]
  putStrLn "dynamecs World QuickCheck"
  quickCheck (withMaxSuccess 300 propSelectionIsSuperset)
  if and results then putStrLn "all World tests passed"
  else error "World tests failed"
