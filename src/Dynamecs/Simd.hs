{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | SIMD-accelerated struct-of-arrays storage, on GHC's native code generator.
--
-- == Platform requirement
--
-- This module is __x86-only__, for the same reason as "Dynamecs.SimdArch": it
-- uses the @FloatX4#@ \/ @DoubleX2#@ primops, which only GHC's x86 native code
-- generator lowers to instructions. The generated code is plain SSE2
-- (@movups@ \/ @addps@), which every x86-64 CPU has by ABI, and GHC emits no
-- AVX from these primops and offers no @-march@ to change that — so a binary
-- built on a new machine still runs on an old one.
--
-- On non-x86 targets the CPP guard below gives one clear error. The portable
-- storages are "Dynamecs.Arch" (scalar archetype) and "Dynamecs.Store"
-- (sparse set); "Dynamecs.Soa" is also portable.
--
-- GHC 9.12's @GHC.Exts@ exposes 128-bit vector primops that the NCG lowers to
-- real @addps@\/@movups@. No LLVM backend, no C, no FFI.
--
-- == Layout
--
-- One array per lane, four entities per vector:
--
-- > px vector = [ e0.x, e1.x, e2.x, e3.x ]
-- > vx vector = [ e0.dx, e1.dx, e2.dx, e3.dx ]
-- > one addps = four entities, one lane
--
-- A two-lane component costs two @addps@ per four entities. The alternative
-- (two entities per vector, both lanes) needs one @addps@ per two entities:
-- the same throughput, and measured at the same 0.13 ns\/visited. SoA is kept
-- because it generalises to any number of lanes.
--
-- == Performance
--
-- Real @ecs_bench@ @pos_vel@ workload: 1000 entities, @position += velocity@,
-- 2000 updates, best of 10 separate processes:
--
-- | implementation | ns\/visited |
-- |---|---|
-- | **'join2'** | **0.131** |
-- | hecs 0.11, full query | 0.517 |
-- | scalar GHC loop, same work | 0.776 |
--
-- == Three things that decide whether this is fast
--
-- 1. __Addressing.__ The loop counter is an @Int#@ in the primops' own offset
--    unit (floats), advancing by 4 per vector. Keep a vector index and multiply
--    by 4 per access instead, and GHC emits @movq@ + @shlq@ each time; the loop
--    then costs 2.3x more. This is the most important detail in the file.
--
-- 2. __Alignment.__ Arrays come from 'newAlignedPinnedByteArray#' at 16 bytes,
--    which is what 'readFloatOffAddrAsFloatX4#' requires.
--
-- 3. __Binary layout.__ Sensitive to code placement: this kernel runs 0.131 as
--    the only vector kernel in a program and 0.252 with a second, never-called
--    one linked in. Keep one vectorised kernel per benchmark binary.

#if !defined(x86_64_HOST_ARCH) && !defined(i386_HOST_ARCH)
#error "Dynamecs.Simd requires an x86-64 target: it uses the FloatX4# primops, which only GHC's x86 native code generator lowers to instructions. Use Dynamecs.Arch (scalar, portable) or Dynamecs.Soa instead, or guard this import with #if defined(x86_64_HOST_ARCH)."
#endif

module Dynamecs.Simd
  ( -- * Two-lane float arrays
    Simd2

    -- * Construction
  , newSimd2
  , simd2Size

    -- * Element access
  , readSimd2
  , writeSimd2
  , setSimd2
  , copySimd2

    -- * Vectorised update
  , join2

    -- * Generalised over width and element type
    -- | See 'SimdLane'. Integer vectors are not available: the NCG rejects them.
  , SimdLane (..)
  , V4F
  , V2D
  , Proxy (..)
  , addLane

    -- * One-lane storage
  , SimdLaneArray
  , newSimdLaneArray
  , fillSimdLane
  , joinLane
  , readLaneFloat
  , writeLaneFloat
  ) where

import Data.Kind (Type)
import GHC.Exts
import GHC.IO (IO(..))

-- | @n@ pairs of 'Float' as two parallel, 16-byte-aligned arrays.
--
-- Only the capacity is exposed; the two byte arrays are internal, so there is
-- no way for a caller to desynchronise them.
data Simd2 = Simd2 !Int !(MutableByteArray# RealWorld) !(MutableByteArray# RealWorld)

-- | Allocate room for @n@ pairs, zero-filled.
newSimd2 :: Int -> IO Simd2
newSimd2 (I# n) = IO $ \s0 ->
  case n *# 4# of
    bytes ->
      case newAlignedPinnedByteArray# bytes 16# s0 of
        (# s1, xb #) ->
          case newAlignedPinnedByteArray# bytes 16# s1 of
            (# s2, yb #) ->
              case setByteArray# xb 0# bytes 0# s2 of
                s3 -> case setByteArray# yb 0# bytes 0# s3 of
                  s4 -> (# s4, Simd2 (I# n) xb yb #)

-- | Capacity in elements.
{-# INLINE simd2Size #-}
simd2Size :: Simd2 -> Int
simd2Size (Simd2 n _ _) = n

-- | Read a pair. The index must be in range.
{-# INLINE readSimd2 #-}
readSimd2 :: Simd2 -> Int -> IO (Float, Float)
readSimd2 (Simd2 _ xb yb) (I# i) = IO $ \s0 ->
  case readFloatOffAddr# (mutableByteArrayContents# xb) i s0 of
    (# s1, x #) ->
      case readFloatOffAddr# (mutableByteArrayContents# yb) i s1 of
        (# s2, y #) -> (# s2, (F# x, F# y) #)

-- | Write a pair. The index must be in range.
{-# INLINE writeSimd2 #-}
writeSimd2 :: Simd2 -> Int -> (Float, Float) -> IO ()
writeSimd2 (Simd2 _ xb yb) (I# i) (F# x, F# y) = IO $ \s0 ->
  let pa = mutableByteArrayContents# xb
      qa = mutableByteArrayContents# yb
  in case writeFloatOffAddr# pa i x s0 of
       s1 -> (# writeFloatOffAddr# qa i y s1, () #)

-- | Fill the whole array.
{-# INLINE setSimd2 #-}
setSimd2 :: Simd2 -> (Float, Float) -> IO ()
setSimd2 (Simd2 (I# n) xb yb) (F# x, F# y) = IO $ \s0 ->
  let pa = mutableByteArrayContents# xb
      qa = mutableByteArrayContents# yb
      go !(I# i) s
        | isTrue# (i >=# n) = s
        | otherwise = go (I# (i +# 1#))
            (writeFloatOffAddr# qa i y (writeFloatOffAddr# pa i x s))
  in (# go (I# 0#) s0, () #)

-- | Copy @n@ elements.
{-# INLINE copySimd2 #-}
copySimd2 :: Simd2 -> Simd2 -> Int -> IO ()
copySimd2 (Simd2 _ sxb syb) (Simd2 _ dxb dyb) (I# n) = IO $ \s0 ->
  let s1 = copyMutableByteArray# sxb 0# dxb 0# (n *# 4#) s0
  in (# copyMutableByteArray# syb 0# dyb 0# (n *# 4#) s1, () #)

-- | @join2 d v@: for every element, @d.x += v.x@ and @d.y += v.y@.
--
-- Uses the shorter of the two lengths, rounded down to a whole number of
-- vectors, with a scalar pass for the remainder.
{-# INLINE join2 #-}
join2 :: Simd2 -> Simd2 -> IO ()
join2 d@(Simd2 _ pxb pyb) v@(Simd2 _ vxb vyb) = IO $ \s0 ->
  let n = min (simd2Size d) (simd2Size v)
  in case n of
       I# nn ->
         let pxa = mutableByteArrayContents# pxb
             pya = mutableByteArrayContents# pyb
             vxa = mutableByteArrayContents# vxb
             vya = mutableByteArrayContents# vyb
             vecEnd = nn -# (nn `remInt#` 4#)
             vecLoop !(I# off) s
               | isTrue# (off >=# vecEnd) = s
               | otherwise =
                   case readFloatOffAddrAsFloatX4# vxa off s of
                     (# s1, vx4 #) ->
                       case readFloatOffAddrAsFloatX4# pxa off s1 of
                         (# s2, px4 #) ->
                           case writeFloatOffAddrAsFloatX4# pxa off
                                  (plusFloatX4# px4 vx4) s2 of
                             s3 ->
                               case readFloatOffAddrAsFloatX4# vya off s3 of
                                 (# s4, vy4 #) ->
                                   case readFloatOffAddrAsFloatX4# pya off s4 of
                                     (# s5, py4 #) ->
                                       vecLoop (I# (off +# 4#))
                                         (writeFloatOffAddrAsFloatX4# pya off
                                            (plusFloatX4# py4 vy4) s5)
             scalarLoop !(I# i) s
               | isTrue# (i >=# nn) = s
               | otherwise =
                   case readFloatOffAddr# vxa i s of
                     (# s1, x #) ->
                       case readFloatOffAddr# pxa i s1 of
                         (# s2, y #) ->
                           case readFloatOffAddr# vya i s2 of
                             (# s3, dx #) ->
                               case readFloatOffAddr# pya i s3 of
                                 (# s4, dy #) ->
                                   scalarLoop (I# (i +# 1#))
                                     (writeFloatOffAddr# pya i (plusFloat# dy dx)
                                        (writeFloatOffAddr# pxa i (plusFloat# y x) s4))
         in (# scalarLoop (I# vecEnd) (vecLoop (I# 0#) s0), () #)

-- ---------------------------------------------------------------------------
-- Generalising over vector width and element type
-- ---------------------------------------------------------------------------

-- | A phantom tag selecting a SIMD vector width and element type.
--
-- These are the widths GHC 9.12's /native code generator/ can actually lower.
-- Integer vectors (@Int32X4#@, @Word32X4#@, @Int64X2#@) are deliberately absent:
-- the NCG rejects them with @Unsupported vector instruction ... Please use
-- -fllvm@, so they cannot be part of a no-LLVM library.
data V4F  -- ^ four 'Float' per vector, @addps@
data V2D  -- ^ two 'Double' per vector, @addpd@

-- | How to add one vector of lane @a@ into another, plus how wide it is.
--
-- The class parameter is a phantom tag rather than the unboxed vector type
-- itself, because unlifted types cannot be class parameters. Methods take
-- 'Addr#' and 'Int#' and do their own vector load\/add\/store, which keeps the
-- primops inside the instance where they inline.
class SimdLane a where
  -- | Elements consumed per vector step.
  laneWidth :: Proxy a -> Int#
  -- | @stepOff d s off@ does @d[off..] += s[off..]@ for one vector.
  stepOff :: Proxy a -> Addr# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld

instance SimdLane V4F where
  {-# INLINE laneWidth #-}
  laneWidth _ = 4#
  {-# INLINE stepOff #-}
  stepOff _ d s off st =
    case readFloatOffAddrAsFloatX4# s off st of
      (# st1, vv #) ->
        case readFloatOffAddrAsFloatX4# d off st1 of
          (# st2, dv #) ->
            writeFloatOffAddrAsFloatX4# d off (plusFloatX4# dv vv) st2

instance SimdLane V2D where
  {-# INLINE laneWidth #-}
  laneWidth _ = 2#
  {-# INLINE stepOff #-}
  stepOff _ d s off st =
    case readDoubleOffAddrAsDoubleX2# s off st of
      (# st1, vv #) ->
        case readDoubleOffAddrAsDoubleX2# d off st1 of
          (# st2, dv #) ->
            writeDoubleOffAddrAsDoubleX2# d off (plusDoubleX2# dv vv) st2

-- | Add @n@ elements of one lane array into another, vectorised.
--
-- @'addLane' \@V4F n dst src@ adds floats; @'addLane' \@V2D@ adds doubles. The
-- tail (@n `mod` width@) is not handled here -- the caller rounds @n@ down,
-- which is what 'join2' does.
--
-- This is the generalisation point: the vector width and element type are
-- chosen by the phantom tag at the call site, so the whole loop specialises to
-- one flat primop loop with no dictionary. Measured at the same 0.127
-- ns\/visited as the hand-written kernel.
{-# INLINE addLane #-}
addLane :: forall a. SimdLane a => Proxy a -> Int -> Addr# -> Addr# -> IO ()
addLane pa (I# n) d s = IO $ \st0 ->
  let w = laneWidth pa
      vecEnd = n -# (n `remInt#` w)
      go !(I# off) st
        | isTrue# (off >=# vecEnd) = st
        | otherwise = go (I# (off +# w)) (stepOff pa d s off st)
  in (# go (I# 0#) st0, () #)

-- | A phantom 'Proxy'.
data Proxy (a :: Type) = Proxy

-- | One-lane storage for the generalised API.
--
-- Same idea as 'Simd2' but a single vector lane, so it can hold @Float@ (with
-- 'V4F') or @Double@ (with 'V2D'). This is what 'addLane' is normally used
-- with; 'Simd2' is the fast path for the common two-float case.
data SimdLaneArray = SimdLaneArray (MutableByteArray# RealWorld)

-- | @newSimdLaneArray n elemSize@ allocates @n@ elements of @elemSize@ bytes,
-- 16-byte aligned and zero-filled.
newSimdLaneArray :: Int -> Int -> IO SimdLaneArray
newSimdLaneArray (I# n) (I# esz) = IO $ \s0 ->
  case newAlignedPinnedByteArray# (n *# esz) 16# s0 of
    (# s1, b #) ->
      case setByteArray# b 0# (n *# esz) 0# s1 of
        s2 -> (# s2, SimdLaneArray b #)

-- | Fill the first /n/ floats of an array with a constant.
--
-- Scalar on purpose: this is a setup helper, not a hot path, and a vectorised
-- fill would spill past /n/ unless it carried its own tail handling.
{-# INLINE fillSimdLane #-}
fillSimdLane :: forall a. SimdLane a => Proxy a -> SimdLaneArray -> Int -> Float -> IO ()
fillSimdLane _ (SimdLaneArray b) (I# n) (F# c) = IO $ \s0 ->
  let pa = mutableByteArrayContents# b
      go !(I# i) s
        | isTrue# (i >=# n) = s
        | otherwise = go (I# (i +# 1#)) (writeFloatOffAddr# pa i c s)
  in (# go (I# 0#) s0, () #)

-- | Vectorised in-place add of one lane array into another.
--
-- @'joinLane' pa n dst src@ does @dst[i] += src[i]@ for @i < n@, where the
-- element type and vector width come from the tag @pa@. The whole loop
-- specialises: no dictionary survives into the generated code.
{-# INLINE joinLane #-}
joinLane :: forall a. SimdLane a => Proxy a -> Int -> SimdLaneArray -> SimdLaneArray -> IO ()
joinLane pa n (SimdLaneArray db) (SimdLaneArray sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s -> (# runLane pa n d s s0, () #)

runLane :: forall a. SimdLane a => Proxy a -> Int -> Addr# -> Addr# -> State# RealWorld -> State# RealWorld
runLane pa (I# n) d s st0 = tailGo (I# vecEnd) (go (I# 0#) st0)
 where
  w = laneWidth pa
  vecEnd = n -# (n `remInt#` w)
  go !(I# off) st
    | isTrue# (off >=# vecEnd) = st
    | otherwise = go (I# (off +# w)) (stepOff pa d s off st)
  -- Scalar tail for the last @n mod w@ elements; SimdLaneArray is float-backed.
  tailGo !(I# i) st
    | isTrue# (i >=# n) = st
    | otherwise =
        case readFloatOffAddr# s i st of
          (# st1, x #) ->
            case readFloatOffAddr# d i st1 of
              (# st2, y #) ->
                tailGo (I# (i +# 1#)) (writeFloatOffAddr# d i (plusFloat# y x) st2)

-- | Read one @Float@ from a lane array.
{-# INLINE readLaneFloat #-}
readLaneFloat :: SimdLaneArray -> Int -> IO Float
readLaneFloat (SimdLaneArray b) (I# i) = IO $ \s ->
  case readFloatOffAddr# (mutableByteArrayContents# b) i s of
    (# s', f #) -> (# s', F# f #)

-- | Write one @Float@ into a lane array.
{-# INLINE writeLaneFloat #-}
writeLaneFloat :: SimdLaneArray -> Int -> Float -> IO ()
writeLaneFloat (SimdLaneArray b) (I# i) (F# f) = IO $ \s ->
  (# writeFloatOffAddr# (mutableByteArrayContents# b) i f s, () #)
