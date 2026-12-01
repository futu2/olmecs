{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for "Dynamecs.Reactive".
--
-- The properties that matter: a write through the reactive view fires the
-- reaction exactly once with the correct before/after values; a write through
-- the plain view does not fire it; and the two views see the same storage.
--
-- The third one is the easiest to get wrong — if the wrapper copied the storage
-- instead of sharing it, every test of the reaction would still pass while the
-- data silently diverged.
module Main (main) where

import Control.Monad
import Data.IORef
import GHC.Generics
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)

import Dynamecs.Component
import Dynamecs.Reactive

data Position = Position !Float !Float deriving (Generic)
data Velocity = Velocity !Float !Float deriving (Generic)

check :: String -> IO Bool -> IO Bool
check name act = do
  ok <- act
  putStrLn ((if ok then "  ok  " else "  FAIL ") ++ name)
  pure ok

-- | A write through the reactive view fires the reaction once, with the old
-- value before and the new value after.
testFiresOnce :: IO Bool
testFiresOnce = do
  s <- newStore @Position 4
  logRef <- newIORef ([] :: [(Int, (Float, Float), (Float, Float))])
  let r = Reaction $ \e old new -> modifyIORef' logRef (++ [(e, old, new)])
  rs <- newReactiveStore s r
  writeReactive rs 2 0 5.0
  log <- readIORef logRef
  pure (log == [(2, (0.0, 0.0), (5.0, 0.0))])

-- | The reaction sees the previous value, not just the new one.
testSeesPrevious :: IO Bool
testSeesPrevious = do
  s <- newStore @Position 4
  writeStore s 1 0 3.0
  logRef <- newIORef ([] :: [((Float, Float), (Float, Float))])
  let r = Reaction $ \_ old new -> modifyIORef' logRef (++ [(old, new)])
  rs <- newReactiveStore s r
  writeReactive rs 1 1 7.0
  log <- readIORef logRef
  pure (log == [((3.0, 0.0), (3.0, 7.0))])

-- | A write through the plain view does not fire the reaction.
testPlainWriteSilent :: IO Bool
testPlainWriteSilent = do
  s <- newStore @Position 4
  cnt <- newIORef (0 :: Int)
  let r = Reaction $ \_ _ _ -> modifyIORef' cnt (+ 1)
  rs <- newReactiveStore s r
  writeStore s 0 0 9.0          -- plain view
  n <- readIORef cnt
  pure (n == 0)

-- | Both views see the same storage.
testSharedStorage :: IO Bool
testSharedStorage = do
  s <- newStore @Position 4
  rs <- newReactiveStore s noReaction
  writeStore s 3 0 4.0          -- written plainly
  a <- readReactive rs 3 0      -- read reactively
  writeReactive rs 3 1 6.0      -- written reactively
  b <- readStore s 3 1          -- read plainly
  pure (a == 4.0 && b == 6.0)

-- | The reaction fires once per write, so N writes give N calls.
testCountsWrites :: IO Bool
testCountsWrites = do
  s <- newStore @Position 8
  (r, cnt) <- counter
  rs <- newReactiveStore s r
  forM_ [0 .. 7] $ \i -> writeReactive rs i 0 (fromIntegral i)
  n <- readIORef cnt
  pure (n == 8)

-- | Replacing the reaction takes effect on the next write.
testReplaceReaction :: IO Bool
testReplaceReaction = do
  s <- newStore @Position 4
  aRef <- newIORef (0 :: Int)
  bRef <- newIORef (0 :: Int)
  let ra = Reaction $ \_ _ _ -> modifyIORef' aRef (+ 1)
      rb = Reaction $ \_ _ _ -> modifyIORef' bRef (+ 1)
  rs <- newReactiveStore s ra
  writeReactive rs 0 0 1.0      -- fires a
  setReaction rs rb
  writeReactive rs 1 0 2.0      -- fires b
  a <- readIORef aRef
  b <- readIORef bRef
  pure (a == 1 && b == 1)

-- | 'withReaction' restores the previous reaction afterwards.
testWithReactionRestores :: IO Bool
testWithReactionRestores = do
  s <- newStore @Position 4
  outerRef <- newIORef (0 :: Int)
  innerRef <- newIORef (0 :: Int)
  let outer = Reaction $ \_ _ _ -> modifyIORef' outerRef (+ 1)
      inner = Reaction $ \_ _ _ -> modifyIORef' innerRef (+ 1)
  rs <- newReactiveStore s outer
  withReaction rs inner $ writeReactive rs 0 0 1.0
  writeReactive rs 1 0 2.0       -- should fire outer again
  o <- readIORef outerRef
  i <- readIORef innerRef
  pure (o == 1 && i == 1)

-- | The two ready-made reactions behave as documented.
testReadyMade :: IO Bool
testReadyMade = do
  s <- newStore @Position 4
  logged <- newIORef ([] :: [String])
  let r = printer (\_ msg -> modifyIORef' logged (++ [msg]))
  rs <- newReactiveStore s r
  writeReactive rs 0 0 1.0
  msgs <- readIORef logged
  case msgs of
    [m] -> pure (take 2 (words m) == ["entity", "0:"])
    _ -> pure False

propOldNew :: Float -> Float -> Float -> Property
propOldNew old new l0 = monadicIO $ do
  s <- run (newStore @Position 4)
  seen <- run (newIORef Nothing)
  let r = Reaction $ \_ o n -> writeIORef seen (Just (o, n))
  rs <- run (newReactiveStore s r)
  run (writeStore s 0 0 old)
  run (writeStore s 0 1 0.0)
  let lane = abs (round l0) `mod` 2
  run (writeReactive rs 0 lane new)
  got <- run (readIORef seen)
  let expect = if lane == 0
                 then Just ((old, 0.0), (new, 0.0))
                 else Just ((old, 0.0), (old, new))
  assert (got == expect)

main :: IO ()
main = do
  putStrLn "dynamecs Reactive tests"
  results <- sequence
    [ check "a reactive write fires the reaction once" testFiresOnce
    , check "the reaction sees the previous value" testSeesPrevious
    , check "a plain write does not fire the reaction" testPlainWriteSilent
    , check "both views share one storage" testSharedStorage
    , check "the reaction fires once per write" testCountsWrites
    , check "replacing the reaction takes effect" testReplaceReaction
    , check "withReaction restores the previous reaction" testWithReactionRestores
    , check "printer and counter behave as documented" testReadyMade
    ]
  putStrLn "dynamecs Reactive QuickCheck"
  quickCheck (withMaxSuccess 200 propOldNew)
  if and results then putStrLn "all Reactive tests passed"
  else error "Reactive tests failed"
