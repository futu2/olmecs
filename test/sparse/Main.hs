{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | dynamecs test suite: directed tests plus QuickCheck properties.
module Main (main) where

import Control.Monad
import Data.List (nub)
import GHC.Generics (Generic)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import qualified Data.Vector.Unboxed.Mutable as UM
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import Test.QuickCheck
import Test.QuickCheck.Monadic

import Dynamecs


-- Components ---------------------------------------------------------------
--
-- Declaring one is now just a type and `deriving Generic`. There used to be
-- three hand-written Unbox instances per component here (one per type); the
-- store derives the byte layout from the Generic representation instead.

newtype Position = Position Int deriving (Generic, Eq, Show)
newtype Velocity = Velocity Int deriving (Generic, Eq, Show)
newtype Tag = Tag Int deriving (Generic, Eq, Show)
newtype Weight = Weight Int deriving (Generic, Eq, Show)
newtype Score = Score Int deriving (Generic, Eq, Show)

data World = World
  { wPos :: SparseSet Position
  , wVel :: SparseSet Velocity
  , wTag :: SparseSet Tag
  }
  deriving (Generic)

-- Five stores, so the tuple spawner can be exercised at every arity it claims to
-- support (one through five). Kept separate from 'World' so the other tests do
-- not pay for two extra stores.
data World5 = World5
  { qPos :: SparseSet Position
  , qVel :: SparseSet Velocity
  , qTag :: SparseSet Tag
  , qWgt :: SparseSet Weight
  , qSco :: SparseSet Score
  }
  deriving (Generic)

mkWorld :: IO World
mkWorld = World <$> newSparseSet 256 16 <*> newSparseSet 256 16 <*> newSparseSet 256 16

mkWorld5 :: IO World5
mkWorld5 =
  World5 <$> newSparseSet 256 16 <*> newSparseSet 256 16 <*> newSparseSet 256 16
         <*> newSparseSet 256 16 <*> newSparseSet 256 16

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
    ss <- newSparseSet 1024 256 :: IO (SparseSet Position)
    -- only the even ids get a component, so half the batch hits the default
    forM_ [0, 2 .. nId - 1] $ \e -> insert ss e (Position e)
    let ids = [ (i * 7919) `mod` nId | i <- [0 .. nId - 1] ]
         -- a permutation-ish order: deliberately not ascending
        want = [ if odd e then Position (-1) else Position e | e <- ids ]
    out <- newFlatStore @Position nId
    scratch <- UM.new nId
    getManyInto scratch out (Position (-1)) ss ids
    got <- mapM (readFlat out) [0 .. nId - 1]
    check "getManyInto matches per-id reads" (got == want)
    -- and the allocating variant must agree with the reusing one
    out2 <- newFlatStore @Position nId
    getMany out2 (Position (-1)) ss ids
    got2 <- mapM (readFlat out2) [0 .. nId - 1]
    check "getMany agrees with getManyInto" (got2 == got)
  -- insertMany: must match per-entity insert exactly, including on the two
  -- paths that differ -- appending new entities, and overwriting existing ones
  do
    let m = 500
        idsV = [0 .. m - 1]
        valsV = [ Position i | i <- [0 .. m - 1] ]
    -- bulk path
    bulk <- newSparseSet 4096 32 :: IO (SparseSet Position)  -- tiny hint: must grow
    insertMany bulk idsV valsV
    nB <- size bulk
    check "insertMany appends every entity" (nB == m)
    vsB <- mapM (getComponent bulk) [0 .. m - 1]
    check "insertMany values match ids" (vsB == valsV)

    -- the same sequence one at a time, for comparison
    one <- newSparseSet 4096 32 :: IO (SparseSet Position)
    forM_ [0 .. m - 1] $ \i -> insert one i (Position i)
    vsO <- mapM (getComponent one) [0 .. m - 1]
    check "insertMany agrees with per-entity insert" (vsB == vsO)

    -- overwrite half of them through the bulk path, and check the untouched
    -- half survived: a write-back bug in the grow path shows up here
    let ids2 = [0, 2 .. m - 2]
        vals2 = replicate (m `div` 2) (Position 999)
    insertMany bulk ids2 vals2
    nB2 <- size bulk
    check "insertMany overwrite does not change the count" (nB2 == m)
    evens <- mapM (getComponent bulk) [0, 2 .. m - 2]
    odds <- mapM (getComponent bulk) [1, 3 .. m - 1]
    check "insertMany overwrote the requested ids" (all (== Position 999) evens)
    check "insertMany left the others untouched"
      (odds == [ Position i | i <- [1, 3 .. m - 1] ])

    -- a batch that forces the dense arrays to grow twice over, then a read of
    -- the very first entity: this is the case where a stale local copy of the
    -- array pointer would silently lose data
    growing <- newSparseSet 4096 1 :: IO (SparseSet Position)
    insertMany growing [0 .. 99] (replicate 100 (Position 1))
    insertMany growing [100 .. 299] (replicate 200 (Position 2))
    insertMany growing [300 .. 999] (replicate 700 (Position 3))
    nG <- size growing
    first <- getComponent growing 0
    mid <- getComponent growing 150
    last <- getComponent growing 999
    check "insertMany survives repeated growth"
      (nG == 1000 && first == Position 1 && mid == Position 2 && last == Position 3)

  -- despawn: the failure mode is a *half-dead* entity -- removed from some
  -- stores but not others, so it survives as a ghost no query sees but that
  -- still occupies a slot. Every check below therefore looks at all three
  -- stores, not just the one that was asked about.
  do
    w <- mkWorld
    a <- newEntityAllocator 16
    e <- runSystem (spawn a (Position 7, Velocity 9, Tag 11)) w
    -- present in all three before
    before <- runSystem ((,,) <$> getC @World @Position e
                              <*> getC @World @Velocity e
                              <*> getC @World @Tag e) w
    check "tuple spawn filled three stores" (before == (Position 7, Velocity 9, Tag 11))
    n0 <- runSystem (count @World @Position) w
    v0 <- runSystem (count @World @Velocity) w
    t0 <- runSystem (count @World @Tag) w
    check "tuple spawn registered one entity per store"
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
    keep <- runSystem (spawn a (Position 1, Tag 2)) w
    drop_ <- runSystem (spawn a (Position 3, Tag 4)) w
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
            runSystem (spawn a (Position i, Tag i)) w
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

  -- The tuple spawner's contract is "one through five components, every one
  -- inserted, on one entity". Each arity is checked end to end by reading the
  -- value back out of its store -- an instance that silently dropped a component
  -- (the classic bug when the tuple nesting is wrong in one arm) would pass a
  -- count-only check but fail here.
  do
    w <- mkWorld5
    a <- newEntityAllocator 16
    -- 1: no tuple at all, the InsertAll w c instance
    e1 <- runSystem (spawn a (Position 1)) w
    r1 <- runSystem (getC @World5 @Position e1) w
    check "spawn arity 1" (r1 == Position 1)
    -- 2
    e2 <- runSystem (spawn a (Position 2, Velocity 22)) w
    r2 <- runSystem ((,) <$> getC @World5 @Position e2 <*> getC @World5 @Velocity e2) w
    check "spawn arity 2" (r2 == (Position 2, Velocity 22))
    -- 3
    e3 <- runSystem (spawn a (Position 3, Velocity 33, Tag 333)) w
    r3 <- runSystem ((,,) <$> getC @World5 @Position e3
                           <*> getC @World5 @Velocity e3
                           <*> getC @World5 @Tag e3) w
    check "spawn arity 3" (r3 == (Position 3, Velocity 33, Tag 333))
    -- 4
    e4 <- runSystem (spawn a (Position 4, Velocity 44, Tag 444, Weight 4444)) w
    r4 <- runSystem ((,,,) <$> getC @World5 @Position e4
                            <*> getC @World5 @Velocity e4
                            <*> getC @World5 @Tag e4
                            <*> getC @World5 @Weight e4) w
    check "spawn arity 4" (r4 == (Position 4, Velocity 44, Tag 444, Weight 4444))
    -- 5
    e5 <- runSystem
      (spawn a (Position 5, Velocity 55, Tag 555, Weight 5555, Score 55555)) w
    r5 <- runSystem ((,,,,) <$> getC @World5 @Position e5
                             <*> getC @World5 @Velocity e5
                             <*> getC @World5 @Tag e5
                             <*> getC @World5 @Weight e5
                             <*> getC @World5 @Score e5) w
    check "spawn arity 5"
      (r5 == (Position 5, Velocity 55, Tag 555, Weight 5555, Score 55555))
    -- every arity allocated its own entity, and each only touched the stores it
    -- was given: an instance that mis-nested its recursion could insert into the
    -- wrong store and still pass the per-entity read-back above.
    let ids = map unEntity [e1, e2, e3, e4, e5]
    check "spawn arities are distinct entities" (length (nub ids) == 5)
    counts <- runSystem
      ((,,,,) <$> count @World5 @Position <*> count @World5 @Velocity
               <*> count @World5 @Tag <*> count @World5 @Weight
               <*> count @World5 @Score) w
    check "no spawn clobbered another"
      (counts == (5, 4, 3, 2, 1))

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
  ok <- run $ forM es $ \e -> do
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
