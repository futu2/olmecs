{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests for the group query API: @cmap@ / @cmapM@ over single components,
-- tuple groups, tuple results, and the virtual 'Entity' component.
--
-- The hot paths (@c -> c@ and @(a, b) -> a@/@b@) are covered in
-- @test/sparse/Main.hs@ against their fused loops. This suite is about the
-- shapes that used to be impossible or ambiguous under the old @mapC@.
module Main (main) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Data.Either (isRight)
import Data.List (isInfixOf)
import Data.IORef
import GHC.Generics (Generic)
import qualified Olmecs as O

data Position = Position !Float !Float deriving (Eq, Show, Generic)
data Velocity = Velocity !Float !Float deriving (Eq, Show, Generic)
data Health = Health !Int deriving (Eq, Show, Generic)
data Score = Score !Int deriving (Eq, Show, Generic)

type World = O.World '[Position, Velocity, Health, Score]

nEntity :: Int
nEntity = 5

check :: String -> Bool -> IO ()
check name ok =
  if ok
    then putStrLn ("  ok  " ++ name)
    else do
      putStrLn ("  FAIL " ++ name)
      error "group-test failed"

build :: IO World
build = do
  w <- O.newWorld @World 32 nEntity
  forM_ [0 .. nEntity - 1] $ \i ->
    O.runSystem
      ( O.spawn
          ( Position (fromIntegral i) 0
          , Velocity 1 0.5
          , Health 10
          , Score 0
          )
      )
      w
  pure w

positions :: World -> IO [Position]
positions w = O.runSystem (O.cfold (\acc p -> p : acc) []) w

healths :: World -> IO [Int]
healths w = O.runSystem (O.cfold (\acc (Health h) -> h : acc) []) w

scores :: World -> IO [Int]
scores w = O.runSystem (O.cfold (\acc (Score s) -> s : acc) []) w

main :: IO ()
main = do
  putStrLn "olmecs group query tests"

  -- 1 -> 1, the specialized in-place path.
  do
    w <- build
    O.runSystem (O.cmap (\(Position x y) -> Position (x + 1) y)) w
    ps <- positions w
    check "cmap (c -> c) updates in place" (reverse ps == map (\i -> Position (fromIntegral i + 1) 0) [0 .. nEntity - 1])

  -- 2 -> 1, both tuple orders. These are the two fused joins.
  do
    w <- build
    O.runSystem (O.cmap (\(Position x y, Velocity vx vy) -> Position (x + vx) (y + vy))) w
    ps <- positions w
    check "cmap ((a,b) -> a) reads both and writes the first" (reverse ps == map (\(i :: Int) -> Position (fromIntegral i + 1) 0.5) [0 .. nEntity - 1])

  do
    w <- build
    O.runSystem (O.cmap (\(Velocity vx vy, Position x y) -> Position (x + vx) (y + vy))) w
    ps <- positions w
    check "cmap ((a,b) -> b) reads both and writes the second" (reverse ps == map (\(i :: Int) -> Position (fromIntegral i + 1) 0.5) [0 .. nEntity - 1])

  -- 2 -> 1 with the same component type on both sides.
  do
    w <- build
    O.runSystem (O.cmap (\(Position x y, Position x' y') -> Position (x + x') (y + y'))) w
    ps <- positions w
    check "cmap ((a,a) -> a) is not ambiguous" (length ps == nEntity)

  -- 1 -> 2: write a tuple of components.
  do
    w <- build
    O.runSystem (O.cmap (\(Velocity vx vy) -> (Health (round (vx * 10)), Score (round (vy * 10))))) w
    hs <- healths w
    ss <- scores w
    check "cmap (a -> (b,c)) writes both results" (reverse hs == replicate nEntity 10 && reverse ss == replicate nEntity 5)

  -- Entity as a readable virtual component, in either position.
  do
    w <- build
    O.runSystem (O.cmap (\(O.Entity e, Health h) -> Health (h + e))) w
    hs <- healths w
    check "cmap ((Entity, a) -> a) reads the entity id" (reverse hs == map (\i -> 10 + i) [0 .. nEntity - 1])

  do
    w <- build
    O.runSystem (O.cmap (\(Position x y, O.Entity e) -> Position (x + fromIntegral e) y)) w
    ps <- positions w
    check "cmap ((a, Entity) -> a) reads the entity id" (reverse ps == map (\i -> Position (fromIntegral i + fromIntegral i) 0) [0 .. nEntity - 1])

  -- cmapM: arbitrary effects, with and without a returned component group.
  do
    w <- build
    seen <- newIORef (0 :: Int)
    O.runSystem
      ( O.cmapM
          ( \(O.Entity e, Position _ _) -> do
              liftIO (modifyIORef' seen (+1))
              O.insertC (O.Entity e) (Health (fromIntegral e + 100))
          )
      )
      w
    n <- readIORef seen
    hs <- healths w
    check "cmapM ((Entity,a) -> ()) runs once per row" (n == nEntity)
    check "cmapM can mutate through the world" (reverse hs == map (\i -> 100 + i) [0 .. nEntity - 1])

  do
    w <- build
    O.runSystem (O.cmapM (\(Position x _) -> pure (Health (round x + 1)))) w
    hs <- healths w
    check "cmapM (a -> System b) writes the result" (reverse hs == map (\i -> i + 1) [0 .. nEntity - 1])

  -- A three-component read group with a two-component result.
  do
    w <- build
    O.runSystem
      ( O.cmap
          ( \(Position x y, Velocity vx vy, Health h) ->
              ( Position (x + vx) (y + vy)
              , Health (h + 1)
              )
          )
      )
      w
    ps <- positions w
    hs <- healths w
    check "cmap ((a,b,c) -> (b,c)) works as a group" (reverse ps == map (\(i :: Int) -> Position (fromIntegral i + 1) 0.5) [0 .. nEntity - 1] && reverse hs == replicate nEntity 11)

  -- Four stored components: exercises the prepared 4-tuple reader and a
  -- two-component write group.
  do
    w <- build
    O.runSystem
      ( O.cmap
          ( \(Position x y, Velocity vx vy, Health h, Score _) ->
              (Position (x + vx) (y + vy), Health (h + 1))
          )
      )
      w
    ps <- positions w
    hs <- healths w
    check "cmap 4-component group reads and writes every row"
      ( reverse ps == map (\(i :: Int) -> Position (fromIntegral i + 1) 0.5) [0 .. nEntity - 1]
          && reverse hs == replicate nEntity 11
      )

  -- Entity in the middle of a three-component group. The prepared reader must
  -- still fill in the row's entity id.
  do
    w <- build
    O.runSystem
      (O.cmap (\(O.Entity e, Position x y, Health _) -> Position (x + fromIntegral e) y))
      w
    ps <- positions w
    check "cmap (Entity, a, b) group keeps the entity id"
      (reverse ps == map (\(i :: Int) -> Position (fromIntegral i * 2) 0) [0 .. nEntity - 1])

  -- Non-aligned three-component join: only even entities have Velocity and
  -- Health, so the source and write stores do not share a dense prefix and the
  -- paired path has to be used.
  do
    let n = 100
    w <- O.newWorld @World 256 n
    forM_ [0 .. n - 1] $ \i -> do
      e <- O.runSystem (O.spawn (Position (fromIntegral i) 0)) w
      when (even i) $ do
        O.runSystem (O.insertC e (Velocity 1 0.5)) w
        O.runSystem (O.insertC e (Health 10)) w
    O.runSystem
      (O.cmap (\(Velocity _ _, Position x y, Health h) -> Health (h + 1)))
      w
    hs <- healths w
    check "cmap 3-component paired path updates only matching rows"
      (length hs == n `div` 2 && all (== 11) hs)

  -- Parallel paths. 100k is above parThreshold, so these actually fork.
  do
    let n = 100000
    w <- O.newWorld @World (n + 1) (n + 1)
    forM_ [0 .. n - 1] $ \_ ->
      O.runSystem (O.spawn (Position 0 0, Velocity 1 0.5)) w
    O.runSystem (O.cmapParWith 4 (\(Velocity vx vy, Position px py) -> Position (px + vx) (py + vy))) w
    ps <- positions w
    check "cmapPar ((a,b) -> b) writes every row" (length ps == n && all (== Position 1 0.5) ps)
    O.runSystem (O.cmapParWith 4 (\(Position x y) -> Position (x + 1) y)) w
    ps' <- positions w
    check "cmapPar (c -> c) writes every row" (length ps' == n && all (== Position 2 0.5) ps')
    O.runSystem (O.cmapParWith 4 (\(Position x y, O.Entity e) -> Position (x + fromIntegral e) y)) w
    psE <- positions w
    check "cmapPar generic ((a, Entity) -> a) writes every row" (length psE == n)

    r <- try (O.runSystem (O.cmapParWith 4 (\(Position x _) -> if x > 1 then error "worker boom" else Position x 0)) w)
    check "cmapPar rethrows a worker exception" $ case (r :: Either SomeException ()) of
      Left e -> "worker boom" `isInfixOf` show e
      Right () -> False

    -- The pool must grow to the requested size, not stay at whatever the
    -- first call created. Each iteration builds a fresh world, so the expected
    -- result is the same at every worker count.
    forM_ [2, 4, 8, 12 :: Int] $ \k -> do
      wk <- O.newWorld @World (n + 1) (n + 1)
      forM_ [0 .. n - 1] $ \_ ->
        O.runSystem (O.spawn (Position 0 0, Velocity 1 0.5)) wk
      O.runSystem (O.cmapParWith k (\(Position x y) -> Position (x + 1) y)) wk
      psK <- positions wk
      check ("cmapParWith " ++ show k ++ " covers every row")
        (length psK == n && all (== Position 1 0) psK)

    -- Two callers share one global pool. Their chunks must not be crossed or
    -- dropped when both submit at the same time.
    let nC = 40000
        stepC = O.cmapParWith 4 (\(Position x y) -> Position (x + 1) y)
        mkWorldC = do
          wc <- O.newWorld @World (nC + 1) (nC + 1)
          forM_ [0 .. nC - 1] $ \_ ->
            O.runSystem (O.spawn (Position 0 0, Velocity 1 0.5)) wc
          pure wc
    wA <- mkWorldC
    wB <- mkWorldC
    ra <- newEmptyMVar :: IO (MVar (Either SomeException ()))
    rb <- newEmptyMVar :: IO (MVar (Either SomeException ()))
    _ <- forkFinally (O.runSystem stepC wA) (putMVar ra)
    _ <- forkFinally (O.runSystem stepC wB) (putMVar rb)
    eA <- takeMVar ra
    eB <- takeMVar rb
    psA <- positions wA
    psB <- positions wB
    check "two concurrent cmapPar callers both finish" (isRight eA && isRight eB)
    check "two concurrent cmapPar callers do not cross-deliver"
      (length psA == nC && all (== Position 1 0) psA
         && length psB == nC && all (== Position 1 0) psB)
  putStrLn "all group tests passed"