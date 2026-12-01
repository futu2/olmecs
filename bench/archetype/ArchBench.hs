{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}

-- | The pos_vel workload on archetype storage.
--
-- Two component shapes, because they measure different amounts of work and
-- only one of them matches upstream @ecs_bench@:
--
--   * @2f@ (default) -- @Position@ and @Velocity@ are two @Float@s each, and
--     the system does two adds. This is what @lschmierer/ecs_bench@ actually
--     specifies (@struct Position { x: f32, y: f32 }@, @p.0 += v.0; p.1 += v.1@),
--     so these numbers are comparable to the Rust frameworks'.
--   * @1f@ -- a single @Double@ field and one add. This is what this benchmark
--     used to do, and it is /not/ the same work as the Rust comparisons; the
--     old "matches hecs" claim came from putting this number next to hecs'.
--
-- Usage: @arch-bench [2f|1f]@. Reports ns per update and ns per visited entity.
module Main (main) where

import Control.Monad
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM

import Dynamecs.Arch

-- Components (hand-written Unbox; no TH) --------------------------------

-- | Two-field component, matching upstream's @struct Position(f32, f32)@.
data Position = Position !Float !Float deriving (Eq, Show)
data Velocity = Velocity !Float !Float deriving (Eq, Show)

newtype instance U.Vector Position = VPosition (U.Vector Float)
newtype instance U.MVector s Position = MVPosition (U.MVector s Float)
instance GM.MVector U.MVector Position where
  basicLength (MVPosition v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVPosition v) = MVPosition (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVPosition a) (MVPosition b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVPosition <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVPosition v) i = do
    x <- GM.basicUnsafeRead v (i * 2)
    y <- GM.basicUnsafeRead v (i * 2 + 1)
    pure (Position x y)
  basicUnsafeWrite (MVPosition v) i (Position x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVPosition v) = GM.basicInitialize v
instance G.Vector U.Vector Position where
  basicUnsafeFreeze (MVPosition v) = VPosition <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VPosition v) = MVPosition <$> G.basicUnsafeThaw v
  basicLength (VPosition v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VPosition v) = VPosition (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VPosition v) i = do
    x <- G.basicUnsafeIndexM v (i * 2)
    y <- G.basicUnsafeIndexM v (i * 2 + 1)
    pure (Position x y)
instance U.Unbox Position

newtype instance U.Vector Velocity = VVelocity (U.Vector Float)
newtype instance U.MVector s Velocity = MVVelocity (U.MVector s Float)
instance GM.MVector U.MVector Velocity where
  basicLength (MVVelocity v) = GM.basicLength v `div` 2
  basicUnsafeSlice i n (MVVelocity v) = MVVelocity (GM.basicUnsafeSlice (i * 2) (n * 2) v)
  basicOverlaps (MVVelocity a) (MVVelocity b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVVelocity <$> GM.basicUnsafeNew (n * 2)
  basicUnsafeRead (MVVelocity v) i = do
    x <- GM.basicUnsafeRead v (i * 2)
    y <- GM.basicUnsafeRead v (i * 2 + 1)
    pure (Velocity x y)
  basicUnsafeWrite (MVVelocity v) i (Velocity x y) = do
    GM.basicUnsafeWrite v (i * 2) x
    GM.basicUnsafeWrite v (i * 2 + 1) y
  basicInitialize (MVVelocity v) = GM.basicInitialize v
instance G.Vector U.Vector Velocity where
  basicUnsafeFreeze (MVVelocity v) = VVelocity <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VVelocity v) = MVVelocity <$> G.basicUnsafeThaw v
  basicLength (VVelocity v) = G.basicLength v `div` 2
  basicUnsafeSlice i n (VVelocity v) = VVelocity (G.basicUnsafeSlice (i * 2) (n * 2) v)
  basicUnsafeIndexM (VVelocity v) i = do
    x <- G.basicUnsafeIndexM v (i * 2)
    y <- G.basicUnsafeIndexM v (i * 2 + 1)
    pure (Velocity x y)
instance U.Unbox Velocity

-- Workload --------------------------------------------------------------

nPos, nPosPerVel, visited, reps :: Int
nPos = 10000
nPosPerVel = 10
visited = nPos `div` nPosPerVel
reps = 2000

-- | The world. @ holds the 9000 entities that have a Position but no
-- Velocity; it is never queried by this benchmark, but it has to exist for the
-- entity counts to match upstream.
data World = World
  { _wPosOnly :: Arch Position
  , wPosPV    :: Arch Position
  , wVelPV    :: Arch Velocity
  }

build :: IO World
build = do
  pOnly <- newArch nPos nPos
  pPV   <- newArch visited nPos
  vPV   <- newArch visited nPos
  forM_ [0 .. nPos - 1] $ \i ->
    if i `mod` nPosPerVel == 0
      then do push pPV i (Position 0 0); push vPV i (Velocity 1 0.5)
      else push pOnly i (Position 0 0)
  pure (World pOnly pPV vPV)

-- The query: only the (Position, Velocity) archetype matches.
-- Two adds, exactly like upstream's physics system.
step :: World -> IO ()
step w = forEachPair (wVelPV w) (wPosPV w) $ \(Velocity vx vy) (Position px py) ->
  Position (px + vx) (py + vy)

timed :: IO a -> IO (Double, a)
timed act = do
  t0 <- utcTimeToPOSIXSeconds <$> Clock.getCurrentTime
  r <- act
  t1 <- utcTimeToPOSIXSeconds <$> Clock.getCurrentTime
  pure (realToFrac (t1 - t0) * 1e9 / fromIntegral reps, r)

-- | Sum the positions after the run, so the work provably happened and the
-- compiler cannot elide the loop.
checksum :: World -> IO Double
checksum w = do
  ps <- components (wPosPV w)
  let f acc (Position x _) = acc + realToFrac x :: Double
  pure (G.foldl' f 0 ps)

main :: IO ()
main = run2f

run2f :: IO ()
run2f = do
  w <- build
  step w
  (t, _) <- timed $ replicateM_ reps (step w)
  n <- count (wPosPV w)
  s <- checksum w
  printf "archetype pos_vel (2xFloat, 2 adds): %.1f ns/update  %.3f ns/visited  (%d matched, checksum %.0f)\n"
    t (t / fromIntegral visited) n s
