{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}

-- | The pos_vel workload, comparing two component layouts on identical data:
--
--   * AoS — @Position@ and @Velocity@ are two-field records (8 bytes per
--     component, interleaved lanes).
--   * SoA — each lane gets its own @Arch Float@.
--
-- Same entities, same updates, same total bytes touched. SoA measured ~33%
-- faster; run this to reproduce it.
--
-- @dynamecs-layout-bench [aos|soa|both]@
module Main (main) where

import Control.Monad
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import System.Environment (getArgs)
import Text.Printf (printf)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM

import Dynamecs.Arch

-- Two-field components (AoS) ---------------------------------------------

data Position = Position !Float !Float
data Velocity = Velocity !Float !Float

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

-- World ----------------------------------------------------------------

nPos, nPerVel, visited, reps :: Int
nPos = 10000
nPerVel = 10
visited = nPos `div` nPerVel
reps = 2000

-- | AoS world: one Arch per component, components are two-field records.
-- | The 9000 Position-only entities are stored but never queried; they exist
-- so the entity counts match upstream.
data AosWorld = AosWorld
  { _aosPosOnly :: Arch Position
  , aosPos     :: Arch Position
  , aosVel     :: Arch Velocity
  }

-- | SoA world: one Arch Float per lane.
data SoaWorld = SoaWorld
  { _soaPosOnlyX :: Arch Float
  , _soaPosOnlyY :: Arch Float
  , soaPosX     :: Arch Float
  , soaPosY     :: Arch Float
  , soaVelX     :: Arch Float
  , soaVelY     :: Arch Float
  }

buildAos :: IO AosWorld
buildAos = do
  po <- newArch nPos nPos
  p  <- newArch visited nPos
  v  <- newArch visited nPos
  forM_ [0 .. nPos - 1] $ \i ->
    if i `mod` nPerVel == 0
      then do push p i (Position 0 0); push v i (Velocity 1 0.5)
      else push po i (Position 0 0)
  pure (AosWorld po p v)

buildSoa :: IO SoaWorld
buildSoa = do
  pox <- newArch nPos nPos; poy <- newArch nPos nPos
  px  <- newArch visited nPos; py <- newArch visited nPos
  vx  <- newArch visited nPos; vy <- newArch visited nPos
  forM_ [0 .. nPos - 1] $ \i ->
    if i `mod` nPerVel == 0
      then do
        push px i 0; push py i 0
        push vx i 1; push vy i 0.5
      else do push pox i 0; push poy i 0
  pure (SoaWorld pox poy px py vx vy)

stepAos :: AosWorld -> IO ()
stepAos w =
  forEachPair (aosVel w) (aosPos w) $ \(Velocity vx vy) (Position px py) ->
    Position (px + vx) (py + vy)

stepSoa :: SoaWorld -> IO ()
stepSoa w =
  forEachPair (soaVelX w) (soaPosX w) (+)
    >> forEachPair (soaVelY w) (soaPosY w) (+)

timed :: IO a -> IO (Double, a)
timed act = do
  t0 <- utcTimeToPOSIXSeconds <$> Clock.getCurrentTime
  r <- act
  t1 <- utcTimeToPOSIXSeconds <$> Clock.getCurrentTime
  pure (realToFrac (t1 - t0) * 1e9 / fromIntegral reps, r)

main :: IO ()
main = do
  args <- getArgs
  let want x = null args || x `elem` args
  when (want "aos") $ do
    w <- buildAos
    stepAos w
    (t, _) <- timed (replicateM_ reps (stepAos w))
    n <- count (aosPos w)
    printf "AoS (Position !Float !Float): %.1f ns/update  %.3f ns/visited  (%d matched)\n"
      t (t / fromIntegral visited) n
  when (want "soa") $ do
    w <- buildSoa
    stepSoa w
    (t, _) <- timed (replicateM_ reps (stepSoa w))
    n <- count (soaPosX w)
    printf "SoA (four Arch Float)       : %.1f ns/update  %.3f ns/visited  (%d matched)\n"
      t (t / fromIntegral visited) n
