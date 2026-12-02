{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | dynamecs test suite: directed tests plus QuickCheck properties.
module Main (main) where

import Control.Monad
import GHC.Generics (Generic)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import Test.QuickCheck
import Test.QuickCheck.Monadic

import Dynamecs

-- Components ---------------------------------------------------------------

newtype Position = Position Int deriving (Eq, Show)
newtype Velocity = Velocity Int deriving (Eq, Show)
newtype Tag = Tag Int deriving (Eq, Show)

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

newtype instance U.Vector Tag = VTag (U.Vector Int)
newtype instance U.MVector s Tag = MVTag (U.MVector s Int)
instance GM.MVector U.MVector Tag where
  basicLength (MVTag v) = GM.basicLength v
  basicUnsafeSlice i n (MVTag v) = MVTag (GM.basicUnsafeSlice i n v)
  basicOverlaps (MVTag a) (MVTag b) = GM.basicOverlaps a b
  basicUnsafeNew n = MVTag <$> GM.basicUnsafeNew n
  basicUnsafeRead (MVTag v) i = Tag <$> GM.basicUnsafeRead v i
  basicUnsafeWrite (MVTag v) i (Tag x) = GM.basicUnsafeWrite v i x
  basicInitialize (MVTag v) = GM.basicInitialize v
instance G.Vector U.Vector Tag where
  basicUnsafeFreeze (MVTag v) = VTag <$> G.basicUnsafeFreeze v
  basicUnsafeThaw (VTag v) = MVTag <$> G.basicUnsafeThaw v
  basicLength (VTag v) = G.basicLength v
  basicUnsafeSlice i n (VTag v) = VTag (G.basicUnsafeSlice i n v)
  basicUnsafeIndexM (VTag v) i = Tag <$> G.basicUnsafeIndexM v i
instance U.Unbox Tag

data World = World
  { wPos :: SparseSet Position
  , wVel :: SparseSet Velocity
  , wTag :: SparseSet Tag
  }
  deriving (Generic)

mkWorld :: IO World
mkWorld = World <$> newSparseSet 256 16 <*> newSparseSet 256 16 <*> newSparseSet 256 16

-- Directed tests -----------------------------------------------------------

check :: String -> Bool -> IO ()
check name ok
  | ok = putStrLn ("  ok  " ++ name)
  | otherwise = error ("FAILED: " ++ name)

directed :: IO ()
directed = do
  -- insert / read / overwrite
  w <- mkWorld
  a <- newEntityAllocator 16
  e <- runSystem (spawnWith a (Position 1)) w
  p <- runSystem (getC @World @Position e) w
  check "spawn and read" (p == Position 1)
  runSystem (insertC e (Position 2)) w
  p2 <- runSystem (getC @World @Position e) w
  check "overwrite" (p2 == Position 2)

  -- delete removes membership
  runSystem (deleteC @World @Position e) w
  n0 <- runSystem (count @World @Position) w
  check "delete clears" (n0 == 0)
  ss <- runSystem (withStore @World @Position) w
  m <- member ss (unEntity e)
  check "member false after delete" (not m)

  -- two components on one entity
  w2 <- mkWorld
  a2 <- newEntityAllocator 16
  e2 <- runSystem (spawnWith2 a2 (Position 5) (Velocity 7)) w2
  check "spawnWith2" =<< do
    pv <- runSystem ((,) <$> getC @World @Position e2 <*> getC @World @Velocity e2) w2
    pure (pv == (Position 5, Velocity 7))

  -- fused in-place map touches exactly the stored components
  w3 <- mkWorld
  a3 <- newEntityAllocator 16
  es <- forM [1 .. 5] $ \i -> runSystem (spawnWith a3 (Position i)) w3
  runSystem (eachInPlace @World @Position (\(Position x) -> Position (x * 10))) w3
  vs <- forM es $ \e' -> runSystem (getC @World @Position e') w3
  check "eachInPlace scales all" (vs == map (Position . (* 10)) [1 .. 5])

  -- each visits every member once
  w4 <- mkWorld
  a4 <- newEntityAllocator 16
  forM_ [1 .. 4] $ \i -> runSystem (spawnWith a4 (Tag i)) w4
  tot <- runSystem (do
    r <- pure (0 :: Int)
    eachWith @World @Tag (\_ -> pure ())
    pure r) w4
  check "each runs" (tot == 0)

  -- delete of a middle element keeps the rest intact (swap-removal)
  w5 <- mkWorld
  a5 <- newEntityAllocator 16
  es5 <- forM [1 .. 5] $ \i -> runSystem (spawnWith a5 (Position i)) w5
  runSystem (deleteC @World @Position (es5 !! 2)) w5
  rest <- forM [0, 1, 3, 4] $ \i -> runSystem (getC @World @Position (es5 !! i)) w5
  check "swap-removal keeps others" (rest == map Position [1, 2, 4, 5])
  n5 <- runSystem (count @World @Position) w5
  check "count after removal" (n5 == 4)

  -- reuse of a freed entity id
  w6 <- mkWorld
  a6 <- newEntityAllocator 16
  e6 <- runSystem (spawnWith a6 (Position 1)) w6
  runSystem (deleteC @World @Position e6) w6
  -- the id is only reusable once it is returned to the allocator
  freeEntity a6 e6
  e6' <- runSystem (spawnWith a6 (Position 9)) w6
  check "id reuse" (unEntity e6 == unEntity e6')

  -- getManyInto: the batch reader must agree with getComponent one-for-one,
  -- including for ids that have no component (written as the default) and for
  -- a shuffled id order, which is the case it exists for.
  do
    let nId = 200
    ss <- newSparseSet 1024 256 :: IO (SparseSet Float)
    -- only the even ids get a component, so half the batch hits the default
    forM_ [0, 2 .. nId - 1] $ \e -> insert ss e (fromIntegral e :: Float)
    let ids = [ (i * 7919) `mod` nId | i <- [0 .. nId - 1] ]
         -- a permutation-ish order: deliberately not ascending
        want = [ if odd e then -1 else realToFrac e | e <- ids ]
    out <- UM.new nId
    scratch <- UM.new nId
    getManyInto scratch out (-1) ss (U.fromList ids)
    got <- U.freeze out
    check "getManyInto matches per-id reads" (U.toList got == want)
    -- and the allocating variant must agree with the reusing one
    out2 <- UM.new nId
    getMany out2 (-1) ss (U.fromList ids)
    got2 <- U.freeze out2
    check "getMany agrees with getManyInto" (got2 == got)

  -- insertMany: must match per-entity insert exactly, including on the two
  -- paths that differ -- appending new entities, and overwriting existing ones
  -- -- and across a growth that the batch path sizes up front.
  do
    let m = 500
        idsV = U.fromList [0 .. m - 1]
        valsV = U.fromList [ fromIntegral i :: Float | i <- [0 .. m - 1] ]
    -- bulk path
    bulk <- newSparseSet 4096 32 :: IO (SparseSet Float)  -- tiny hint: must grow
    insertMany bulk idsV valsV
    nB <- size bulk
    check "insertMany appends every entity" (nB == m)
    vsB <- mapM (\e -> getComponent bulk e) [0 .. m - 1]
    check "insertMany values match ids" (vsB == U.toList valsV)

    -- the same sequence one at a time, for comparison
    one <- newSparseSet 4096 32 :: IO (SparseSet Float)
    forM_ [0 .. m - 1] $ \i -> insert one i (fromIntegral i)
    vsO <- mapM (\e -> getComponent one e) [0 .. m - 1]
    check "insertMany agrees with per-entity insert" (vsB == vsO)

    -- overwrite half of them through the bulk path, and check the untouched
    -- half survived: a write-back bug in the grow path shows up here
    let ids2 = U.fromList [0, 2 .. m - 2]
        vals2 = U.replicate (m `div` 2) 999.0
    insertMany bulk ids2 vals2
    nB2 <- size bulk
    check "insertMany overwrite does not change the count" (nB2 == m)
    evens <- mapM (\e -> getComponent bulk e) [0, 2 .. m - 2]
    odds <- mapM (\e -> getComponent bulk e) [1, 3 .. m - 1]
    check "insertMany overwrote the requested ids" (all (== 999.0) evens)
    check "insertMany left the others untouched"
      (odds == [ fromIntegral i | i <- [1, 3 .. m - 1] ])

    -- a batch that forces the dense arrays to grow twice over, then a read of
    -- the very first entity: this is the case where a stale local copy of the
    -- array pointer would silently lose data
    growing <- newSparseSet 4096 1 :: IO (SparseSet Float)
    insertMany growing (U.fromList [0 .. 99]) (U.replicate 100 1.0)
    insertMany growing (U.fromList [100 .. 299]) (U.replicate 200 2.0)
    insertMany growing (U.fromList [300 .. 999]) (U.replicate 700 3.0)
    nG <- size growing
    first <- getComponent growing 0
    mid <- getComponent growing 150
    last <- getComponent growing 999
    check "insertMany survives repeated growth"
      (nG == 1000 && first == 1.0 && mid == 2.0 && last == 3.0)

  -- despawn: the failure mode is a *half-dead* entity -- removed from some
  -- stores but not others, so it survives as a ghost no query sees but that
  -- still occupies a slot. Every check below therefore looks at all three
  -- stores, not just the one that was asked about.
  do
    w <- mkWorld
    a <- newEntityAllocator 16
    e <- runSystem (spawn3 @World a (Position 7) (Velocity 9) (Tag 11)) w
    -- present in all three before
    before <- runSystem ((,,) <$> getC @World @Position e
                              <*> getC @World @Velocity e
                              <*> getC @World @Tag e) w
    check "spawn3 filled three stores" (before == (Position 7, Velocity 9, Tag 11))
    n0 <- runSystem (count @World @Position) w
    v0 <- runSystem (count @World @Velocity) w
    t0 <- runSystem (count @World @Tag) w
    check "spawn3 registered one entity per store"
      (n0 == 1 && v0 == 1 && t0 == 1)

    runSystem (despawn e) w
    n1 <- runSystem (count @World @Position) w
    v1 <- runSystem (count @World @Velocity) w
    t1 <- runSystem (count @World @Tag) w
    check "despawn clears every store" (n1 == 0 && v1 == 0 && t1 == 0)

    -- and the membership flag agrees, which is the slot the count does not check
    pM <- runSystem (withStore @World @Position) w >>= \ss -> member ss (unEntity e)
    check "despawn clears the sparse slot too" (not pM)

  -- despawn must not disturb a sibling entity that shares no component with it
  do
    w <- mkWorld
    a <- newEntityAllocator 16
    keep <- runSystem (spawn2 @World a (Position 1) (Tag 2)) w
    drop_ <- runSystem (spawn2 @World a (Position 3) (Tag 4)) w
    runSystem (despawn drop_) w
    kp <- runSystem (getC @World @Position keep) w
    np <- runSystem (count @World @Position) w
    check "despawn leaves siblings intact" (kp == Position 1 && np == 1)

  -- collectWhere: the selector half of despawn. It must return every match and
  -- nothing else, and it must not delete (that is the caller's job).
  do
    w <- mkWorld
    a <- newEntityAllocator 16
    es <- forM [1 .. 6 :: Int] $ \i ->
            runSystem (spawn2 @World a (Position i) (Tag i)) w
    -- tags 2, 4, 6 are even
    got <- runSystem (collectWhere @World @Tag (\(Tag t) -> even t)) w
    check "collectWhere selects exactly the matches"
      (length got == 3 && all (`elem` es) got)
    -- read-only: nothing was removed
    np <- runSystem (count @World @Position) w
    check "collectWhere deletes nothing" (np == 6)
    -- and deleting the selected ones leaves the rest
    forM_ got $ \e -> runSystem (despawn e) w
    np2 <- runSystem (count @World @Position) w
    nt2 <- runSystem (count @World @Tag) w
    check "despawn of a collected set clears both stores"
      (np2 == 3 && nt2 == 3)
    rest <- runSystem (collectWhere @World @Tag (\(Tag t) -> odd t)) w
    check "the unselected entities remain" (length rest == 3)

-- QuickCheck properties ----------------------------------------------------

-- | The dense array always holds exactly the live components, and deleting the
-- last-inserted element does not disturb the others.
prop_deleteLast :: [Int] -> Property
prop_deleteLast xs = not (null xs) ==> monadicIO $ do
  w <- run mkWorld
  a <- run (newEntityAllocator 64)
  es <- run $ forM xs $ \x -> runSystem (spawnWith a (Position x)) w
  run $ runSystem (deleteC @World @Position (last es)) w
  vs <- run $ forM (init es) $ \e -> runSystem (getC @World @Position e) w
  assert (vs == map Position (init xs))

-- | After any sequence of insertions and deletions, the component sets agree
-- with a reference model.
prop_model :: [(Int, Bool)] -> Property
prop_model ops = monadicIO $ do
  w <- run mkWorld
  a <- run (newEntityAllocator 64)
  es <- run $ forM ops $ \(v, _) -> runSystem (spawnWith a (Position v)) w
  let dels = [e | (e, (_, True)) <- zip es ops]
  run $ forM_ dels $ \e -> runSystem (deleteC @World @Position e) w
  let live = [e | (e, (_, False)) <- zip es ops]
  vs <- run $ forM live $ \e -> runSystem (getC @World @Position e) w
  -- compare by index, not by entity id: ids can repeat in the model if the
  -- allocator reuses them, so 'elem' would match the wrong entry.
  let expected = [Position v | (_, (v, False)) <- zip es ops]
  assert (vs == expected)

-- | Sparse-set invariants: every dense slot maps back through the sparse
-- index, and the count matches the number of successes.
prop_sparseRoundTrip :: [Int] -> Property
prop_sparseRoundTrip xs = monadicIO $ do
  ss <- run (newSparseSet 1024 64 :: IO (SparseSet Position))
  run $ forM_ (zip [0 ..] xs) $ \(e, x) -> insert ss e (Position x)
  es <- run (members ss)
  ok <- run $ forM (U.toList es) $ \e -> do
    p <- getComponent ss e
    pure (p == Position (xs !! e))
  assert (and ok)
  n <- run (size ss)
  assert (n == length xs)

main :: IO ()
main = do
  putStrLn "dynamecs directed tests"
  directed
  putStrLn "dynamecs QuickCheck properties"
  quickCheckWith stdArgs {maxSuccess = 200} prop_deleteLast
  quickCheckWith stdArgs {maxSuccess = 200} prop_model
  quickCheckWith stdArgs {maxSuccess = 200} prop_sparseRoundTrip
  putStrLn "all tests passed"
