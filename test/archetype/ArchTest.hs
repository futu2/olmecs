{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests for archetype storage: alignment, swap-removal, index bookkeeping.
module Main (main) where

import Control.Monad
import GHC.Generics (Generic)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import qualified Data.Vector.Unboxed.Mutable as UM
import Test.QuickCheck
import Test.QuickCheck.Monadic

import Dynamecs.Arch
import Dynamecs.ArchWorld
import Dynamecs.Entity

newtype Position = Position Int deriving (Eq, Show)
newtype Velocity = Velocity Int deriving (Eq, Show)

newtype instance U.Vector Position = VPosition (U.Vector Int)
newtype instance U.MVector s Position = MVPosition (U.MVector s Int)
instance GM.MVector U.MVector Position where
  basicLength (MVPosition v) = GM.basicLength v
  basicUnsafeSlice i n (MVPosition v) = MVPosition (GM.basicUnsafeSlice i n v)
  basicOverlaps (MVPosition a) (MVPosition b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVPosition <$> GM.basicUnsafeNew n
  basicUnsafeRead (MVPosition v) i = Position <$> GM.basicUnsafeRead v i
  basicUnsafeWrite (MVPosition v) i (Position x) = GM.basicUnsafeWrite v i x
  basicInitialize (MVPosition v) = GM.basicInitialize v
instance G.Vector U.Vector Position where
  basicUnsafeFreeze (MVPosition v) = VPosition <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VPosition v) = MVPosition <$> G.basicUnsafeThaw v
  basicLength (VPosition v) = G.basicLength v
  basicUnsafeSlice i n (VPosition v) = VPosition (G.basicUnsafeSlice i n v)
  basicUnsafeIndexM (VPosition v) i = Position <$> G.basicUnsafeIndexM v i
instance U.Unbox Position

newtype instance U.Vector Velocity = VVelocity (U.Vector Int)
newtype instance U.MVector s Velocity = MVVelocity (U.MVector s Int)
instance GM.MVector U.MVector Velocity where
  basicLength (MVVelocity v) = GM.basicLength v
  basicUnsafeSlice i n (MVVelocity v) = MVVelocity (GM.basicUnsafeSlice i n v)
  basicOverlaps (MVVelocity a) (MVVelocity b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVVelocity <$> GM.basicUnsafeNew n
  basicUnsafeRead (MVVelocity v) i = Velocity <$> GM.basicUnsafeRead v i
  basicUnsafeWrite (MVVelocity v) i (Velocity x) = GM.basicUnsafeWrite v i x
  basicInitialize (MVVelocity v) = GM.basicInitialize v
instance G.Vector U.Vector Velocity where
  basicUnsafeFreeze (MVVelocity v) = VVelocity <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VVelocity v) = MVVelocity <$> G.basicUnsafeThaw v
  basicLength (VVelocity v) = G.basicLength v
  basicUnsafeSlice i n (VVelocity v) = VVelocity (G.basicUnsafeSlice i n v)
  basicUnsafeIndexM (VVelocity v) i = Velocity <$> G.basicUnsafeIndexM v i
instance U.Unbox Velocity

-- | One archetype holding both components, as a record of aligned arches.
data Unit = Unit (Arch Position) (Arch Velocity) deriving (Generic)

check :: String -> Bool -> IO ()
check name ok
  | ok = putStrLn ("  ok  " ++ name)
  | otherwise = error ("FAILED: " ++ name)

directed :: IO ()
directed = do
  p <- newArch 64 256
  v <- newArch 64 256
  let u = Unit p v
  a <- newEntityAllocator 256

  -- spawn 5 entities with both components
  es <- forM [1 .. 5] $ \i ->
    spawnIn2 a u (Position i) (Velocity (i * 10))
  check "spawnIn2 returns distinct entities"
    (length (U.toList (U.fromList (map unEntity es))) == 5)

  -- both arrays must be index-aligned: entry i of p and v is the same entity
  np <- count p
  nv <- count v
  check "both arrays same length" (np == nv && np == 5)
  aligned <- forM [0 .. np - 1] $ \i -> do
    ep <- entityAt p i
    ev <- entityAt v i
    pure (ep == ev)
  check "arrays are index-aligned" (and aligned)

  -- the join reads the matching components
  eachJoinArch u (\(Velocity vv) (Position pp) -> Position (pp + vv))
  ps <- components p
  check "join updated positions"
    (U.toList ps == map Position [11, 22, 33, 44, 55])

  -- lookup by entity id
  let e3 = es !! 2
  i3 <- findEntity p (unEntity e3)
  check "findEntity locates" (i3 == 2)

  -- swap-removal keeps both arrays aligned
  removeFrom2 @Unit @Position @Velocity u (es !! 1)
  np' <- count p
  nv' <- count v
  aligned' <- forM [0 .. np' - 1] $ \i -> do
    ep <- entityAt p i
    ev <- entityAt v i
    pure (ep == ev)
  check "aligned after swap-removal" (np' == 4 && nv' == 4 && and aligned')
  gone <- findEntity p (unEntity (es !! 1))
  check "removed entity is gone" (gone < 0)

  -- remaining values are intact and still paired with the right entities
  present <- forM [0, 2, 3, 4] $ \k -> do
    i <- findEntity p (unEntity (es !! k))
    if i < 0 then pure Nothing else do
      pv <- UM.unsafeRead (archVals p) i
      vv <- UM.unsafeRead (archVals v) i
      pure (Just (pv, vv))
  check "surviving pairs intact"
    (present == [Just (Position 11, Velocity 10), Just (Position 33, Velocity 30)
                , Just (Position 44, Velocity 40), Just (Position 55, Velocity 50)])

-- | Sparse-round-trip property on an Arch: after any insert/remove sequence,
-- every live entity is findable and its component matches.
data Op = Ins Int | Del Int deriving (Show)

instance Arbitrary Op where
  arbitrary = oneof [Ins <$> choose (0, 7), Del <$> choose (0, 7)]

prop_archInvariants :: [Op] -> Property
prop_archInvariants ops = monadicIO $ do
  p <- run (newArch 64 256)
  a <- run (newEntityAllocator 256)
  model <- run $ foldM (step p a) [] ops
  -- check: count matches, every live entity's component matches the model,
  -- and entity/component arrays are aligned
  n <- run (count p)
  assert (n == length model)
  aligned <- run $ forM [0 .. n - 1] $ \i -> do
    e <- entityAt p i
    i' <- findEntity p e
    pure (i' == i)
  assert (and aligned)
  ok <- run $ forM model $ \(eid, val) -> do
    i <- findEntity p eid
    if i < 0 then pure False else do
      Position x <- UM.unsafeRead (archVals p) i
      pure (x == val)
  assert (and ok)
  where
    step p a model (Ins k) = do
      e <- allocEntity a
      insertOrUpdate p (unEntity e) k
      pure ((unEntity e, k) : filter ((/= unEntity e) . fst) model)
    step p a model (Del k) = do
      case [e | (e, _) <- model, e `mod` 8 == k] of
        (e : _) -> do
          i <- findEntity p e
          when (i >= 0) $ do
            _ <- swapRemoveAt p i
            freeEntity a (Entity e)
          pure (filter ((/= e) . fst) model)
        [] -> pure model

    insertOrUpdate p e k = do
      i <- findEntity p e
      if i >= 0
        then UM.unsafeWrite (archVals p) i (Position k)
        else push p e (Position k)

main :: IO ()
main = do
  putStrLn "dynamecs archetype tests"
  directed
  putStrLn "dynamecs archetype QuickCheck"
  quickCheckWith stdArgs {maxSuccess = 200} prop_archInvariants
  putStrLn "all archetype tests passed"
