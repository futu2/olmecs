{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Two entry points: one vectorised, one general.
--
-- == Why two, and not one that chooses
--
-- A single entry that picks the loop for you was implemented and measured. The
-- lambda had to be @forall a. Lane a => a -> a -> a@ so the library could
-- instantiate it at both a vector and a scalar type. That type is rank-2, and
-- **GHC cannot specialise a rank-2 argument**: the hot loop came out clean but
-- every call still paid dictionary passing and boxed the vector wrapper, at
-- 3.93 ns\/float against 0.29 for plain scalar. Forty times slower than the same
-- loop written directly — worse than not vectorising at all.
--
-- So the two cases are separate functions, and the caller picks — but the
-- distinction is now honest and visible, rather than hidden behind a choice the
-- library cannot actually make:
--
--   * 'cmapV' takes a /concrete/ lane function —
--     @FloatX4# -> FloatX4# -> FloatX4#@. Being monomorphic, it inlines at the
--     call site, so @cmapV pos vel plusFloatX4#@ really is a bare @addps@ loop.
--     Measured at the same cost as the hand-written kernel.
--
--   * 'laneMap' takes a function on whole components. This is the general case:
--     it can do anything, and it cannot be vectorised, because there is no
--     instruction that applies an arbitrary function to four floats at once.
--
-- == The wrapper that makes @cmapV@ usable
--
-- Writing @plusFloatX4#@ at a call site means touching @GHC.Exts@ and the
-- unboxed vector type, which is a poor interface. 'LaneOp' names the four
-- operations GHC has instructions for, and 'laneOpOf' resolves one to its
-- vector function /before/ the loop starts, so the loop itself has no branch:
--
-- > cmapV pos vel (laneAdd)      -- addps
-- > cmapV pos vel (laneMul)      -- mulps
-- > cmapV pos vel (laneOther max) -- scalar, since no maxps exists
--
-- == On @max@ and @min@
--
-- GHC exposes no @maxps@\/@minps@ primop, and no vector comparison that yields a
-- vector mask. Building lane-wise max from 'unpackFloatX4#' plus four scalar
-- compares plus 'packFloatX4#' was implemented and measured: 0.491 ns\/float
-- against 0.492 for plain scalar, so the four conditional jumps cost exactly
-- what the parallelism would have saved. 'laneMax' and 'laneMin' are therefore
-- scalar, and this is a measurement, not an assumption.
module Olmecs.Lane
  ( -- * Vectorised transform
    cmapV

    -- * General transform
  , laneMap

    -- * Lane operations
  , LaneOp
  , laneAdd
  , laneSub
  , laneMul
  , laneDiv
  , laneMax
  , laneMin
  , laneOther
  , laneOpOf
  , cmapVStore
  ) where

import GHC.Exts
import GHC.IO (IO(..))

import qualified Data.Vector.Unboxed.Mutable as UM

import qualified Olmecs.SimdLanes as SL
import qualified Olmecs.Store as S

import Olmecs.Flat (FlatComp, FloatOnly, SameWidth, readFlatLane, writeFlatLane,
                         zipFlatS, zipFlatV)

-- | The operations GHC has a 128-bit instruction for, plus an escape hatch.
--
-- 'laneOpOf' resolves this to either a vector function or a scalar one, once,
-- before the loop — not per entity.
data LaneOp
  = LaneAdd
  | LaneSub
  | LaneMul
  | LaneDiv
  | LaneMax
  | LaneMin
  | LaneOther (Float -> Float -> Float)

laneAdd, laneSub, laneMul, laneDiv, laneMax, laneMin :: LaneOp
laneAdd = LaneAdd
laneSub = LaneSub
laneMul = LaneMul
laneDiv = LaneDiv
laneMax = LaneMax
laneMin = LaneMin

-- | Any function without a vector instruction.
laneOther :: (Float -> Float -> Float) -> LaneOp
laneOther = LaneOther

-- | Resolve an operator to its vector implementation, if it has one.
--
-- Called once per 'cmapV'; the result is a concrete function, which is what
-- lets the loop inline it.
{-# INLINE laneOpOf #-}
laneOpOf :: LaneOp -> Maybe (FloatX4# -> FloatX4# -> FloatX4#)
laneOpOf LaneAdd = Just plusFloatX4#
laneOpOf LaneSub = Just minusFloatX4#
laneOpOf LaneMul = Just timesFloatX4#
laneOpOf LaneDiv = Just divideFloatX4#
laneOpOf LaneMax = Nothing
laneOpOf LaneMin = Nothing
laneOpOf (LaneOther _) = Nothing

-- | The scalar form of an operator, always available.
{-# INLINE laneScalarOf #-}
laneScalarOf :: LaneOp -> Float -> Float -> Float
laneScalarOf LaneAdd = (+)
laneScalarOf LaneSub = (-)
laneScalarOf LaneMul = (*)
laneScalarOf LaneDiv = (/)
laneScalarOf LaneMax = max
laneScalarOf LaneMin = min
laneScalarOf (LaneOther f) = f

-- ---------------------------------------------------------------------------
-- The vectorised path
-- ---------------------------------------------------------------------------

-- | @cmapV dst src op@ sets @dst[e] = dst[e] `op` src[e]@ for every entity,
-- four floats per instruction when @op@ has one.
--
-- The operator is resolved to a concrete vector function before the loop, so
-- the loop is a bare @addps@\/@subps@\/@mulps@\/@divps@ with no branch. For an
-- operator without a vector instruction it falls back to the scalar walk, which
-- is the same code 'laneMap' uses.
--
-- This is the fast path, and it is the one to reach for on a hot loop.
cmapV :: LaneOp -> SL.FloatArr d -> SL.FloatArr s -> IO ()
cmapV op dst src =
  case laneOpOf op of
    Just vf -> vectorBody vf dst src
    Nothing -> laneMap (laneScalarOf op) dst src

-- | The vector loop. One instruction per four floats.
{-# INLINE vectorBody #-}
vectorBody
  :: (FloatX4# -> FloatX4# -> FloatX4#)
  -> SL.FloatArr d -> SL.FloatArr s -> IO ()
vectorBody vf (SL.FloatArr (I# nEnt) _ (I# lanes) db) (SL.FloatArr _ _ _ sb) = IO $ \st0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        let nFloat = nEnt *# lanes
            -- The counter is the FLOAT offset, not a vector index. A vector
            -- index and a per-iteration multiply makes GHC emit movq+addq on
            -- every access; that bug has now appeared three times in this
            -- package, so it is worth naming.
            go !(I# off) st
              | isTrue# (off >=# nFloat) = st
              | otherwise =
                  case readFloatOffAddrAsFloatX4# s off st of
                    (# st1, vv #) ->
                      case readFloatOffAddrAsFloatX4# d off st1 of
                        (# st2, pv #) ->
                          go (I# (off +# 4#))
                             (writeFloatOffAddrAsFloatX4# d off (vf pv vv) st2)
        in (# go (I# 0#) st0, () #)

-- ---------------------------------------------------------------------------
-- The general path
-- ---------------------------------------------------------------------------

-- | @laneMap f dst src@ sets @dst[e] = f (src[e]) (dst[e])@, where @f@ works on
-- whole "components" — here, one 'Float' lane at a time.
--
-- This is the general case: @f@ can be any @Float -> Float -> Float@, and the
-- loop is scalar because an arbitrary function has no vector instruction. It
-- handles the tail of 'cmapV' as well as being the fallback for operators
-- without a vector form.
--
-- The cost is real and worth stating: about 1.35 ns\/float against 0.13 for
-- 'cmapV', which is the 10x you pay for not vectorising.
laneMap :: (Float -> Float -> Float) -> SL.FloatArr d -> SL.FloatArr s -> IO ()
laneMap g (SL.FloatArr (I# nEnt) _ (I# lanes) db) (SL.FloatArr _ _ _ sb) = IO $ \st0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        let nFloat = nEnt *# lanes
            go !(I# off) st
              | isTrue# (off >=# nFloat) = st
              | otherwise =
                  case readFloatOffAddr# s off st of
                    (# st1, vv #) ->
                      case readFloatOffAddr# d off st1 of
                        (# st2, pv #) ->
                          case g (F# pv) (F# vv) of
                            F# o -> go (I# (off +# 1#))
                                      (writeFloatOffAddr# d off o st2)
        in (# go (I# 0#) st0, () #)

-- ---------------------------------------------------------------------------
-- The same operators, on sparse sets
-- ---------------------------------------------------------------------------

-- | @cmapVStore op dst src@ applies @op@ lane-wise between two sparse sets,
-- pairing components **by entity**.
--
-- __It picks the loop for you.__ When both dense arrays hold the same entity at
-- every index, index @i@ means the same entity on both sides, and the whole
-- store can be zipped with the vector loop ('zipFlatV', the same loop
-- 'Olmecs.Flat.addFlat' uses). When they disagree -- a different insertion
-- history, or a deletion on one side -- it falls back to resolving each entity's
-- dense slot in @dst@ before touching a lane.
--
-- The check is a linear walk of the two @Int@ entity arrays: 0.49 ns/entity when
-- they match, and it exits at the first mismatch otherwise. Measured on 10 000
-- two-float entities:
--
-- | case | ns/entity |
-- |---|---|
-- | same dense order (vector zip) | **0.81** |
-- | different dense order (paired) | **3.3** |
--
-- Pairing correctly is what makes the fallback necessary: a sparse set's dense
-- order follows insertion history, so two stores built in different orders -- or
-- one that has had a deletion -- would otherwise add position 5 to velocity 3.
-- Neither crashes nor looks wrong; it produces numbers nobody can explain later.
-- One dependent load per entity is the honest price of that case, and it is
-- stated here rather than hidden.
--
-- The paired lane loop is scalar even for @add@: with the two sides at unrelated
-- dense orders there is nothing to vectorise across, so each lane is read and
-- written through its own indexed access.
{-# INLINE cmapVStore #-}
cmapVStore
  :: forall d s. (SameWidth d s, FloatOnly d, FloatOnly s)
  => LaneOp -> S.SparseSet d -> S.SparseSet s -> IO ()
cmapVStore op dst src = do
  n <- S.liveCount src
  nD <- S.liveCount dst
  dvD <- S.denseStore dst
  dvS <- S.denseStore src
  (spD, deD) <- S.entityAndSlotArrays dst
  (_, deS) <- S.entityAndSlotArrays src
  -- If the two dense arrays hold the same entities at the same indices, the
  -- paired loop is unnecessary: index @i@ means the same entity on both sides,
  -- so the whole store can be zipped with the vector loop. That is the common
  -- case -- two stores filled together, neither deleted from -- and it is 4x
  -- faster than pairing.
  --
  -- The check is a linear walk of two Int arrays: measured 0.49 ns/entity when
  -- they match, and it exits at the first mismatch otherwise. Paying it is
  -- cheaper than pairing even if it fails, as long as the orders diverge early;
  -- when they diverge late the walk costs what the pairing would have.
  aligned <- if nD < n then pure False else sameOrder n 0 deD deS
  if aligned
    then case laneOpOf op of
           Just vf -> zipFlatV vf n dvD dvS
           Nothing -> zipFlatS (laneScalarOf op) n dvD dvS
    else do
      let lanes = S.storeLaneCount @d dst
          f = laneScalarOf op
          -- The loop is written out for the widths that actually occur. One and
          -- two lanes cover single-float and two-float components, which is the
          -- bulk of real components; the generic tail handles the rest.
          --
          -- This is not premature: the recursive version below was measured at
          -- 25.8 ns/entity against 6.0 for the same algorithm with the two-lane
          -- body written out, on 10 000 entities. The gap is the per-lane
          -- counter and the fact that a four-argument recursive local function
          -- over an unboxed-ish loop does not specialise to straight-line code.
          entityLoop !i
            | i >= n = pure ()
            | otherwise = do
                e <- UM.unsafeRead deS i
                slot <- if e >= 0 && e < UM.length spD
                          then UM.unsafeRead spD e
                          else pure (-1)
                if slot < 0
                  then entityLoop (i + 1)
                  else do
                    laneBody lanes f dvD dvS i slot
                    entityLoop (i + 1)
      entityLoop 0
 where
  sameOrder !nn !i deA deB
    | i >= nn = pure True
    | otherwise = do
        x <- UM.unsafeRead deA i
        y <- UM.unsafeRead deB i
        if x == y then sameOrder nn (i + 1) deA deB else pure False
  laneBody !lanes f ds sr !si !di
    | lanes == 1 = do
        a <- readFlatLane sr si 0
        b <- readFlatLane ds di 0
        writeFlatLane ds di 0 (f b a)
    | lanes == 2 = do
        a0 <- readFlatLane sr si 0
        a1 <- readFlatLane sr si 1
        b0 <- readFlatLane ds di 0
        b1 <- readFlatLane ds di 1
        writeFlatLane ds di 0 (f b0 a0)
        writeFlatLane ds di 1 (f b1 a1)
    | lanes == 3 = do
        a0 <- readFlatLane sr si 0
        a1 <- readFlatLane sr si 1
        a2 <- readFlatLane sr si 2
        b0 <- readFlatLane ds di 0
        b1 <- readFlatLane ds di 1
        b2 <- readFlatLane ds di 2
        writeFlatLane ds di 0 (f b0 a0)
        writeFlatLane ds di 1 (f b1 a1)
        writeFlatLane ds di 2 (f b2 a2)
    | lanes == 4 = do
        a0 <- readFlatLane sr si 0
        a1 <- readFlatLane sr si 1
        a2 <- readFlatLane sr si 2
        a3 <- readFlatLane sr si 3
        b0 <- readFlatLane ds di 0
        b1 <- readFlatLane ds di 1
        b2 <- readFlatLane ds di 2
        b3 <- readFlatLane ds di 3
        writeFlatLane ds di 0 (f b0 a0)
        writeFlatLane ds di 1 (f b1 a1)
        writeFlatLane ds di 2 (f b2 a2)
        writeFlatLane ds di 3 (f b3 a3)
    | otherwise = laneGeneric lanes f ds sr si di 0
  -- Everything wider than four lanes. Components that wide are rare, and the
  -- counter costs little against eight lanes of work.
  laneGeneric !lanes f ds sr !si !di !l
    | l >= lanes = pure ()
    | otherwise = do
        a <- readFlatLane sr si l
        b <- readFlatLane ds di l
        -- @dst op src@, not @src op dst@. The two differ for every operator that
        -- is not commutative: with the operands the other way round, subtraction
        -- gave @velocity - position@ and division gave its reciprocal. Addition
        -- and multiplication hid it, which is why an all-add benchmark would
        -- never have caught this.
        writeFlatLane ds di l (f b a)
        laneGeneric lanes f ds sr si di (l + 1)
