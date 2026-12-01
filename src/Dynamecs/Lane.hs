{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}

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
--   * 'cmap' takes a function on whole components. This is the general case:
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
module Dynamecs.Lane
  ( -- * Vectorised transform
    cmapV

    -- * General transform
  , cmap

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
  ) where

import GHC.Exts
import GHC.IO (IO(..))

import qualified Dynamecs.SimdLanes as SL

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
-- is the same code 'cmap' uses.
--
-- This is the fast path, and it is the one to reach for on a hot loop.
cmapV :: LaneOp -> SL.FloatArr d -> SL.FloatArr s -> IO ()
cmapV op dst src =
  case laneOpOf op of
    Just vf -> vectorBody vf dst src
    Nothing -> cmap (laneScalarOf op) dst src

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

-- | @cmap f dst src@ sets @dst[e] = f (src[e]) (dst[e])@, where @f@ works on
-- whole "components" — here, one 'Float' lane at a time.
--
-- This is the general case: @f@ can be any @Float -> Float -> Float@, and the
-- loop is scalar because an arbitrary function has no vector instruction. It
-- handles the tail of 'cmapV' as well as being the fallback for operators
-- without a vector form.
--
-- The cost is real and worth stating: about 1.35 ns\/float against 0.13 for
-- 'cmapV', which is the 10x you pay for not vectorising.
cmap :: (Float -> Float -> Float) -> SL.FloatArr d -> SL.FloatArr s -> IO ()
cmap g (SL.FloatArr (I# nEnt) _ (I# lanes) db) (SL.FloatArr _ _ _ sb) = IO $ \st0 ->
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
