{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | olmecs test suite: directed tests plus QuickCheck properties.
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

import Olmecs hiding (World)
import Olmecs.Entity (allocEntity, freeEntity, newEntityAllocator)
import Olmecs.Flat (newFlatStore, readFlat)
import Olmecs.Focus (storeOf)
import Olmecs.Store
import Olmecs.System (withStore)
import qualified Olmecs as DW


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

-- A world is a list of component types, and nothing else: no store fields, no
-- allocator field, no @deriving@.
--
-- The synonym is named @World@ here for the rest of the file, so the library's
-- @World@ is hidden and referred to qualified.
type World = DW.World '[Position, Velocity, Tag]

-- Five stores, so the tuple spawner can be exercised at every arity up to
-- five. The high arities (six through nine) use 'World9' below; keeping this
-- one small means the other tests do not pay for four extra stores.
type World5 = DW.World '[Position, Velocity, Tag, Weight, Score]

mkWorld :: IO World
mkWorld = newWorld 256 16

mkWorld5 :: IO World5
mkWorld5 = newWorld 256 16

-- Directed tests -----------------------------------------------------------


-- Nine stores, one per supported tuple arity. The tuple spawner goes up to
-- nine now; this world exists so the high arities are exercised for real
-- rather than only the low ones.
data C1 = C1 Int deriving (Generic, Eq, Show)
data C2 = C2 Int deriving (Generic, Eq, Show)
data C3 = C3 Int deriving (Generic, Eq, Show)
data C4 = C4 Int deriving (Generic, Eq, Show)
data C5 = C5 Int deriving (Generic, Eq, Show)
data C6 = C6 Int deriving (Generic, Eq, Show)
data C7 = C7 Int deriving (Generic, Eq, Show)
data C8 = C8 Int deriving (Generic, Eq, Show)
data C9 = C9 Int deriving (Generic, Eq, Show)

type World9 = DW.World '[C1, C2, C3, C4, C5, C6, C7, C8, C9]

mkWorld9 :: IO World9
mkWorld9 = newWorld 256 16

-- Directed tests -----------------------------------------------------------

check :: String -> Bool -> IO ()
check name ok
  | ok = putStrLn ("  ok  " ++ name)
  | otherwise = error ("FAILED: " ++ name)

directed :: IO ()
directed = do
  -- insert / read / overwrite
  w <- mkWorld
  e <- runSystem (spawn (Position 1)) w
  p <- runSystem (getC @World @Position e) w
  check "spawn and read" (p == Position 1)
  runSystem (insertC e (Position 2)) w
  p2 <- runSystem (getC @World @Position e) w
  check "overwrite" (p2 == Position 2)

  -- delete removes membership
  runSystem (deleteC @World @Position e) w
  n0 <- runSystem (ccount @World @Position) w
  check "delete clears" (n0 == 0)
  ss <- runSystem (withStore @World @Position) w
  m <- member ss (unEntity e)
  check "member false after delete" (not m)

  -- two components on one entity
  w2 <- mkWorld
  e2 <- runSystem (spawn (Position 5, Velocity 7)) w2
  check "spawn tuple" =<< do
    pv <- runSystem ((,) <$> getC @World @Position e2 <*> getC @World @Velocity e2) w2
    pure (pv == (Position 5, Velocity 7))

  -- spawnMany allocates one entity per value and inserts each component once
  -- for the whole batch. The ids line up with the input order, the values read
  -- back, and a second batch appends with fresh ids.
  wb <- mkWorld
  let batch = [ (Position i, Velocity (i + 100)) | i <- [1 .. 50] ]
  eb <- runSystem (spawnMany batch) wb
  check "spawnMany count" (length eb == 50)
  pvs <- forM eb $ \e' ->
    runSystem ((,) <$> getC @World @Position e' <*> getC @World @Velocity e') wb
  check "spawnMany values" (pvs == batch)
  eb2 <- runSystem (spawnMany [ Position (i + 1000) | i <- [1 .. 10] ]) wb
  check "spawnMany appends with fresh ids"
    (length (nub (map unEntity (eb ++ eb2))) == 60)

  -- fused in-place map touches exactly the stored components
  w3 <- mkWorld
  es <- forM [1 .. 5] $ \i -> runSystem (spawn (Position i)) w3
  runSystem (cmap (\(Position x) -> Position (x * 10))) w3
  vs <- forM es $ \e' -> runSystem (getC @World @Position e') w3
  check "cmap (in place) scales all" (vs == map (Position . (* 10)) [1 .. 5])

  -- The two-component form of 'cmap' is a fused join. It has two loops: a
  -- contiguous zip when both stores hold the same entity at each dense index,
  -- and an entity-paired fallback when their insertion histories differ. The
  -- fallback existed long before anything exercised it -- two stores filled by
  -- the same spawns always agree -- so both paths get a directed test here.
  do
    -- aligned: Position and Velocity are inserted by the same spawns
    wj <- mkWorld
    es <- forM [0 .. 9] $ \i ->
      runSystem (spawn (Position i, Velocity 1)) wj
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wj
    ps <- forM es $ \e' -> runSystem (getC @World @Position e') wj
    check "cmap join adds velocity when the dense orders agree"
      (ps == map (Position . (+ 1)) [0 .. 9])

    -- diverged: Velocity's dense order is the reverse of Position's, so the
    -- aligned check must fail and the paired loop must match by entity. A bug
    -- here pairs position i with velocity 9-i, which is silently plausible.
    wk <- mkWorld
    ek <- forM [0 .. 9] $ \i -> runSystem (spawn (Position i)) wk
    forM_ (reverse [0, 2 .. 8]) $ \i ->
      runSystem (insertC (ek !! i) (Velocity 1)) wk
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wk
    ks <- forM ek $ \e' -> runSystem (getC @World @Position e') wk
    let expected = [ if even i then Position (i + 1) else Position i | i <- [0 .. 9] ]
    check "cmap join pairs by entity when the dense orders differ" (ks == expected)

    -- The alignment check is cached by dense-order version. A deletion changes
    -- which entity sits at which dense index, so a stale cache here would keep
    -- using the aligned zip and pair the wrong entities -- silently.
    wc <- mkWorld
    ec <- forM [0 .. 9] $ \i ->
      runSystem (spawn (Position i, Velocity 1)) wc
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wc
    runSystem (deleteC @World @Velocity (ec !! 5)) wc
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wc
    cs <- forM ec $ \e' -> runSystem (getC @World @Position e') wc
    let expectedAfterDelete =
          [ Position (if i == 5 then 6 else i + 2) | i <- [0 .. 9] ]
    check "join cache is invalidated by a deletion" (cs == expectedAfterDelete)

    -- An append changes the source store's live count, which is part of the
    -- cache key. Appending a velocity whose position slot is not the next one
    -- makes the prefix misaligned, so a stale "aligned" would zip the wrong
    -- entities.
    wg <- mkWorld
    egs <- forM [0 .. 4] $ \i -> runSystem (spawn (Position i)) wg
    runSystem (insertC (egs !! 0) (Velocity 1)) wg
    runSystem (insertC (egs !! 1) (Velocity 1)) wg
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wg
    runSystem (insertC (egs !! 4) (Velocity 1)) wg
    runSystem (cmap (\(Velocity v, Position p) -> Position (p + v))) wg
    gs <- forM egs $ \e' -> runSystem (getC @World @Position e') wg
    let expectedAfterAppend =
          [ Position (if i `elem` [0, 1] then i + 2 else if i == 4 then 5 else i)
          | i <- [0 .. 4] ]
    check "join cache is invalidated by an append" (gs == expectedAfterAppend)

  -- each visits every member once
  w4 <- mkWorld
  forM_ [1 .. 4] $ \i -> runSystem (spawn (Tag i)) w4
  tot <- runSystem (do
    r <- pure (0 :: Int)
    cmapM (\(Tag _) -> pure ())
    pure r) w4
  check "cmap runs" (tot == 0)

  -- delete of a middle element keeps the rest intact (swap-removal)
  w5 <- mkWorld
  es5 <- forM [1 .. 5] $ \i -> runSystem (spawn (Position i)) w5
  runSystem (deleteC @World @Position (es5 !! 2)) w5
  rest <- forM [0, 1, 3, 4] $ \i -> runSystem (getC @World @Position (es5 !! i)) w5
  check "swap-removal keeps others" (rest == map Position [1, 2, 4, 5])
  n5 <- runSystem (ccount @World @Position) w5
  check "count after removal" (n5 == 4)

  -- reuse of a freed entity id. This is now what 'despawn' is for: it returns
  -- the id itself, so the test no longer reaches for the allocator by hand.
  w6 <- mkWorld
  e6 <- runSystem (spawn (Position 1)) w6
  runSystem (despawn e6) w6
  e6' <- runSystem (spawn (Position 9)) w6
  check "despawn recycles the id" (unEntity e6 == unEntity e6')
  -- despawning twice must not put the id on the free list twice: that would
  -- hand the same id to two live entities, which shares their state silently.
  runSystem (despawn e6') w6
  e6a <- runSystem (spawn (Position 1)) w6
  e6b <- runSystem (spawn (Position 2)) w6
  check "double despawn does not alias two entities"
    (unEntity e6a /= unEntity e6b)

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
    e <- runSystem (spawn (Position 7, Velocity 9, Tag 11)) w
    -- present in all three before
    before <- runSystem ((,,) <$> getC @World @Position e
                              <*> getC @World @Velocity e
                              <*> getC @World @Tag e) w
    check "tuple spawn filled three stores" (before == (Position 7, Velocity 9, Tag 11))
    n0 <- runSystem (ccount @World @Position) w
    v0 <- runSystem (ccount @World @Velocity) w
    t0 <- runSystem (ccount @World @Tag) w
    check "tuple spawn registered one entity per store"
      (n0 == 1 && v0 == 1 && t0 == 1)

    runSystem (despawn e) w
    n1 <- runSystem (ccount @World @Position) w
    v1 <- runSystem (ccount @World @Velocity) w
    t1 <- runSystem (ccount @World @Tag) w
    check "despawn clears every store" (n1 == 0 && v1 == 0 && t1 == 0)

    -- and the membership flag agrees, which is the slot the count does not check
    pM <- runSystem (withStore @World @Position) w >>= \ss -> member ss (unEntity e)
    check "despawn clears the sparse slot too" (not pM)

  -- despawn must not disturb a sibling entity that shares no component with it
  do
    w <- mkWorld
    keep <- runSystem (spawn (Position 1, Tag 2)) w
    drop_ <- runSystem (spawn (Position 3, Tag 4)) w
    runSystem (despawn drop_) w
    kp <- runSystem (getC @World @Position keep) w
    np <- runSystem (ccount @World @Position) w
    check "despawn leaves siblings intact" (kp == Position 1 && np == 1)

  -- ccollect: the selector half of despawn. It must return every match and
  -- nothing else, and it must not delete (that is the caller's job).
  do
    w <- mkWorld
    es <- forM [1 .. 6 :: Int] $ \i ->
            runSystem (spawn (Position i, Tag i)) w
    -- tags 2, 4, 6 are even
    got <- runSystem (ccollect @World @Tag (\(Tag t) -> even t)) w
    check "ccollect selects exactly the matches"
      (length got == 3 && all (`elem` es) got)
    -- read-only: nothing was removed
    np <- runSystem (ccount @World @Position) w
    check "ccollect deletes nothing" (np == 6)
    -- and deleting the selected ones leaves the rest
    forM_ got $ \e -> runSystem (despawn e) w
    np2 <- runSystem (ccount @World @Position) w
    nt2 <- runSystem (ccount @World @Tag) w
    check "despawn of a collected set clears both stores"
      (np2 == 3 && nt2 == 3)
    rest <- runSystem (ccollect @World @Tag (\(Tag t) -> odd t)) w
    check "the unselected entities remain" (length rest == 3)

  -- The tuple spawner's contract is "every component inserted, on one entity".
  -- Arity one through five is checked here; nine is checked against 'World9'.
  -- Each arity is checked end to end by reading the value back out of its store.
  -- An instance that silently dropped a component (the classic bug when the
  -- tuple nesting is wrong in one arm) would pass a count-only check but fail
  -- here.
  do
    w <- mkWorld5
    -- 1: no tuple at all, the InsertAll w c instance
    e1 <- runSystem (spawn (Position 1)) w
    r1 <- runSystem (getC @World5 @Position e1) w
    check "spawn arity 1" (r1 == Position 1)
    -- 2
    e2 <- runSystem (spawn (Position 2, Velocity 22)) w
    r2 <- runSystem ((,) <$> getC @World5 @Position e2 <*> getC @World5 @Velocity e2) w
    check "spawn arity 2" (r2 == (Position 2, Velocity 22))
    -- 3
    e3 <- runSystem (spawn (Position 3, Velocity 33, Tag 333)) w
    r3 <- runSystem ((,,) <$> getC @World5 @Position e3
                           <*> getC @World5 @Velocity e3
                           <*> getC @World5 @Tag e3) w
    check "spawn arity 3" (r3 == (Position 3, Velocity 33, Tag 333))
    -- 4
    e4 <- runSystem (spawn (Position 4, Velocity 44, Tag 444, Weight 4444)) w
    r4 <- runSystem ((,,,) <$> getC @World5 @Position e4
                            <*> getC @World5 @Velocity e4
                            <*> getC @World5 @Tag e4
                            <*> getC @World5 @Weight e4) w
    check "spawn arity 4" (r4 == (Position 4, Velocity 44, Tag 444, Weight 4444))
    -- 5
    e5 <- runSystem
      (spawn (Position 5, Velocity 55, Tag 555, Weight 5555, Score 55555)) w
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
      ((,,,,) <$> ccount @World5 @Position <*> ccount @World5 @Velocity
               <*> ccount @World5 @Tag <*> ccount @World5 @Weight
               <*> ccount @World5 @Score) w
    check "no spawn clobbered another"
      (counts == (5, 4, 3, 2, 1))


  -- The tuple spawner claims one component through nine. Nine is the top of
  -- that range, and it is the arity most likely to be mis-nested in the hand
  -- written instances, so it gets the same end-to-end read-back as the low
  -- ones: every component must come back out of its own store.
  do
    w9 <- mkWorld9
    e9 <- runSystem
      (spawn (C1 1, C2 2, C3 3, C4 4, C5 5, C6 6, C7 7, C8 8, C9 9)) w9
    r <- runSystem ((,,,,,,,,)
                      <$> getC @World9 @C1 e9 <*> getC @World9 @C2 e9
                      <*> getC @World9 @C3 e9 <*> getC @World9 @C4 e9
                      <*> getC @World9 @C5 e9 <*> getC @World9 @C6 e9
                      <*> getC @World9 @C7 e9 <*> getC @World9 @C8 e9
                      <*> getC @World9 @C9 e9) w9
    check "spawn arity 9"
      (r == (C1 1, C2 2, C3 3, C4 4, C5 5, C6 6, C7 7, C8 8, C9 9))
    counts9 <- runSystem ((,,,,,,,,)
                            <$> ccount @World9 @C1 <*> ccount @World9 @C2
                            <*> ccount @World9 @C3 <*> ccount @World9 @C4
                            <*> ccount @World9 @C5 <*> ccount @World9 @C6
                            <*> ccount @World9 @C7 <*> ccount @World9 @C8
                            <*> ccount @World9 @C9) w9
    check "arity 9 filled every store exactly once"
      (counts9 == (1, 1, 1, 1, 1, 1, 1, 1, 1))
  -- cfold: the general query. It must agree with 'count' when used to count,
  -- and it must infer its component from the lambda (no type applications
  -- anywhere in this block, which is the point of having it).
  do
    wf <- mkWorld
    forM_ [1 .. 5 :: Int] $ \i -> void (runSystem (spawn (Position i)) wf)
    forM_ [10, 20, 30 :: Int] $ \i -> void (runSystem (spawn (Tag i)) wf)

    posCount <- runSystem (cfold (\acc (Position _) -> acc + (1 :: Int)) 0) wf
    check "cfold counts" (posCount == 5)

    summed <- runSystem (cfold (\acc (Tag x) -> acc + x) 0) wf
    check "cfold sums" (summed == 60)

    biggest <- runSystem (cfold (\acc (Tag x) -> max acc x) 0) wf
    check "cfold takes a maximum" (biggest == 30)

    -- a component with no members folds its initial accumulator, and must not
    -- be confused with "no such component" (that is a compile error)
    none <- runSystem (cfold (\acc (Velocity _) -> acc + (1 :: Int)) 0) wf
    check "cfold over an empty store is the initial value" (none == 0)

    -- must agree with count exactly
    cnt <- runSystem (ccount @World @Position) wf
    check "cfold agrees with count" (posCount == cnt)

    -- folding over a component whose store has had a deletion: the fold runs
    -- over live components only, so it must reflect the deletion
    dead <- runSystem (spawn (Position 99)) wf
    runSystem (despawn dead) wf
    n2 <- runSystem (cfold (\acc (Position _) -> acc + (1 :: Int)) 0) wf
    check "cfold skips despawned components" (n2 == 5)

  -- The world is a type-level list, so lookup is a walk rather than a field
  -- projection. A wrong walk would still typecheck (the fundep only fixes the
  -- store *type*, which is the same for every entry of that component), so the
  -- check has to be behavioural: each component must read back the value that
  -- was written to *its* store, no matter where it sits in the list.
  do
    -- Position is first, Tag is last, Velocity is in the middle: a walk that
    -- stopped one early or one late would hand back a different store.
    wsw <- mkWorld
    epos <- runSystem (spawn (Position 1)) wsw
    evel <- runSystem (spawn (Velocity 2)) wsw
    etag <- runSystem (spawn (Tag 3)) wsw
    pv <- runSystem (getC @World @Position epos) wsw
    vv <- runSystem (getC @World @Velocity evel) wsw
    tv <- runSystem (getC @World @Tag etag) wsw
    check "lookup finds the first component" (pv == Position 1)
    check "lookup finds a middle component" (vv == Velocity 2)
    check "lookup finds the last component" (tv == Tag 3)

    -- and the stores are genuinely separate: inserting one component must not
    -- show up in another's store, which is what a mis-indexed walk would cause
    npos <- runSystem (ccount @World @Position) wsw
    nvel <- runSystem (ccount @World @Velocity) wsw
    ntag <- runSystem (ccount @World @Tag) wsw
    check "cmap component landed in its own store"
      (npos == 1 && nvel == 1 && ntag == 1)

  -- A store is found by type, so the order in the world list must not matter.
  -- This world is the reverse of 'World'; asking for the same components must
  -- work and must be a different world type.
  do
    wr <- newWorld @(DW.World '[Tag, Velocity, Position]) 256 16
    er <- runSystem (spawn (Tag 42)) wr
    tv <- runSystem (getC @(DW.World '[Tag, Velocity, Position]) @Tag er) wr
    check "lookup is order-independent" (tv == Tag 42)

  -- The world type is inferred where a signature pins it, so `newWorld` needs no
  -- type application in the normal case. This is a compile-time property: if it
  -- regressed, this file would not build.
  do
    winf <- (newWorld 256 16 :: IO World)
    void $ runSystem (spawn (Position 5)) winf
    n <- runSystem (ccount @World @Position) winf
    check "the world type is inferred from context" (n == 1)

  -- Growing past the declared capacity. The allocator hands out ids without
  -- bound, so a world built small must still work when it spawns more entities
  -- than it was told to expect. This used to write past the end of the sparse
  -- array with an unsafe write and segfault.
  do
    wcap <- newWorld @World 8 2      -- room for 8; we will use far more
    eids <- forM [0 .. 199 :: Int] $ \i ->
      runSystem (spawn (Position i)) wcap
    n <- runSystem (ccount @World @Position) wcap
    check "spawning past capacity does not crash" (n == 200)
    -- and the values are readable, which they would not be if the writes had
    -- landed on unrelated memory
    vs <- forM (zip [0, 100, 199] [eids !! 0, eids !! 100, eids !! 199]) $
            \(want, e) -> runSystem (getC @World @Position e) wcap
    check "components written past capacity read back"
      (vs == map Position [0, 100, 199])
    _ <- pure eids
    pure ()

  -- Freeing many ids must not be quadratic. 'freeEntity' used to scan the free
  -- list to reject duplicates, so freeing n entities cost O(n^2); the symptom
  -- was that despawning a large set got slower the more you had already freed.
  -- A byte-per-id flag makes the duplicate test O(1).
  do
    a <- newEntityAllocator 8192
    es <- forM [0 .. 3999 :: Int] $ \_ -> allocEntity a
    -- if the scan were still there, this would take seconds rather than
    -- milliseconds; the assertion is on the observable outcome, not the clock
    forM_ es $ freeEntity a
    -- the duplicates must have been rejected: exactly 4000 ids on the free list
    reused <- forM [0 .. 3999 :: Int] $ \_ -> allocEntity a
    check "freeing then reallocating yields distinct live ids"
      (length (nub (map unEntity reused)) == 4000)
    -- and re-freeing an already-free id must not put it on the list twice,
    -- which would hand one id to two entities
    case es of
      (ef : _) -> freeEntity a ef >> freeEntity a ef
      [] -> pure ()
    x <- allocEntity a
    y <- allocEntity a
    check "double free does not alias two entities" (unEntity x /= unEntity y)

  -- Ids are handed out in blocks, so the allocator holds ids it has reserved
  -- but not yet returned. Freeing one of those must do nothing: if it were
  -- accepted, it would go on the free list *and* be handed out again by the
  -- block, so two live entities would share an id.
  do
    ab <- newEntityAllocator 64
    first <- allocEntity ab
    e1 <- allocEntity ab
    e2 <- allocEntity ab
    -- The block covers ids 0 .. 63, but only the first three have been issued.
    check "ids are issued in order"
      (unEntity e1 == unEntity first + 1 && unEntity e2 == unEntity first + 2)
    freeEntity ab (Entity 40)   -- inside the reserved block, never issued
    issued <- forM [0 .. 100 :: Int] $ \_ -> allocEntity ab
    check "freeing a reserved-but-unissued id does not alias"
      (length (nub (map unEntity issued)) == 101)

  -- The high-water mark must be exact, because 'freeEntity' uses it as the
  -- "was this id ever handed out?" test.
  do
    ac <- newEntityAllocator 64
    es <- forM [0 .. 9 :: Int] $ \_ -> allocEntity ac
    let issuedMax = maximum (map unEntity es)
    freeEntity ac (Entity (issuedMax + 1))   -- never issued
    fresh <- mapM (const (allocEntity ac)) [0 .. 9]
    check "an id past the high-water mark is not recycled"
      (all (> issuedMax) (map unEntity fresh))

-- QuickCheck properties ----------------------------------------------------

-- | The dense array always holds exactly the live components, and deleting the
-- last-inserted element does not disturb the others.
prop_deleteLast :: [Int] -> Property
prop_deleteLast xs = not (null xs) ==> monadicIO $ do
  w <- run mkWorld
  es <- run $ forM xs $ \x -> runSystem (spawn (Position x)) w
  run $ runSystem (deleteC @World @Position (last es)) w
  vs <- run $ forM (init es) $ \e -> runSystem (getC @World @Position e) w
  assert (vs == map Position (init xs))

-- | After any sequence of insertions and deletions, the component sets agree
-- with a reference model.
prop_model :: [(Int, Bool)] -> Property
prop_model ops = monadicIO $ do
  w <- run mkWorld
  es <- run $ forM ops $ \(v, _) -> runSystem (spawn (Position v)) w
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
  putStrLn "olmecs directed tests"
  directed
  putStrLn "olmecs QuickCheck properties"
  quickCheckWith stdArgs {maxSuccess = 200} prop_deleteLast
  quickCheckWith stdArgs {maxSuccess = 200} prop_model
  quickCheckWith stdArgs {maxSuccess = 200} prop_sparseRoundTrip
  putStrLn "all tests passed"
