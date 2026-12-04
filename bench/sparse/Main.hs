{-# LANGUAGE DataKinds #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | The pos_vel workload on sparse-set storage.
--
-- The components are two-field @Float@ records and the system does two adds,
-- matching upstream @lschmierer/ecs_bench@ (@struct Position { x: f32, y: f32 }@,
-- @p.0 += v.0; p.1 += v.1@). Using a single @Double@ field here — as this
-- benchmark used to — halves the arithmetic and makes the resulting number
-- incomparable to the Rust frameworks'.
module Main (main) where

import Control.Monad
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)

import GHC.Generics (Generic)

import Dynamecs hiding (World)
import Dynamecs.Focus (storeOf)
import Dynamecs.Store (denseComponents, defaultCapacity)
import qualified Dynamecs as DW

-- Components -------------------------------------------------------------
--
-- A component is a type and a `deriving (Generic)`; the store derives the byte
-- layout. The hand-written Unbox instances this file used to carry had already
-- gone stale against the library -- the bench no longer compiled -- so they are
-- deleted rather than ported.
--
-- Two-field @Float@ records, matching upstream @lschmierer/ecs_bench@
-- (@struct Position { x: f32, y: f32 }@, @p.0 += v.0; p.1 += v.1@).

data Position = Position !Float !Float deriving (Eq, Show, Generic)
data Velocity = Velocity !Float !Float deriving (Eq, Show, Generic)

-- The world: a list of component types, nothing else.
type World = DW.World '[Position, Velocity]

nPos, nPosPerVel :: Int
nPos = 10000
nPosPerVel = 10
visited :: Int
visited = nPos `div` nPosPerVel

reps :: Int
reps = 2000

timeIt :: IO a -> IO (Double, a)
timeIt act = do
  u0 <- Clock.getCurrentTime
  r <- act
  u1 <- Clock.getCurrentTime
  let t0 = realToFrac (utcTimeToPOSIXSeconds u0) :: Double
      t1 = realToFrac (utcTimeToPOSIXSeconds u1) :: Double
  pure ((t1 - t0) * 1e9 / fromIntegral reps, r)

build :: IO World
build = do
  w <- newWorld defaultCapacity nPos
  runSystem (forM_ [0 .. nPos - 1] $ \i -> do
      e <- spawnWith (Position 0 0) :: System World Entity
      when (i `mod` nPosPerVel == 0) $ insertC e (Velocity 1 0.5)
    ) w
  pure w

-- | The physics system: for entities with a Velocity, position += velocity.
--
-- Two adds, matching upstream. Note it cannot be a single in-place map over
-- Positions, because only the 1000 entities with a Velocity are updated; the
-- join is what has to be cheap. This is the dynamecs equivalent of hecs'
-- @query::<(&Velocity, &mut Position)>()@.
step :: System World ()
step = mapC $ \(Velocity vx vy, Position px py) ->
  Position (px + vx) (py + vy)

main :: IO ()
main = do
  w <- build
  runSystem step w
  (t, _) <- timeIt $ runSystem (replicateM_ reps step) w
  -- Read a value back so the loop cannot be elided. The store is obtained by
  -- type, since a World has no fields to project.
  ps <- denseComponents (storeOf @World @Position w)
  let f acc (Position x _) = acc + realToFrac x :: Double
      s = foldl' f 0 ps
  printf "dynamecs sparse pos_vel (2xFloat, 2 adds) %8.1f ns/update  %6.2f ns/visited  (checksum %.0f)\n"
    t (t / fromIntegral visited) s
