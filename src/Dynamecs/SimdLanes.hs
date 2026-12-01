{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A SIMD archetype with an <emphasis>arbitrary</emphasis> number of @Float@
-- lanes per component.
--
-- == Why this is a separate module from "Dynamecs.SimdArch"
--
-- "Dynamecs.SimdArch" hard-codes two floats per entity, which makes its
-- addressing statically known. This module takes the lane count as a runtime
-- value, so one implementation covers @f32x2@, @f32x4@, @f32x8@ and anything
-- else. The trade is one multiply per entity on the cold accessors; the hot
-- join loop multiplies once, outside the loop, and is unchanged.
--
-- The key observation that makes this possible: /the lane count does not change
-- the loop structure at all/. @position += velocity@ over @L@ floats per entity
-- is just "add two flat float arrays elementwise, where each array is
-- @entities * L@ long". @L@ only decides the array length. So the SIMD body is
-- identical for every component width — one @addps@ per four floats, whatever
-- the component shape.
--
-- == What this does and does not buy
--
-- It makes the /storage/ shape-generic. It does not change how many bytes one
-- @addps@ moves: a 128-bit register still covers four floats. A wider component
-- therefore costs proportionally more instructions per entity:
--
-- | component | floats per entity | @addps@ per entity |
-- |---|---|---|
-- | @f32x2@ | 2 | 0.5 |
-- | @f32x4@ | 4 | 1.0 |
-- | @f32x8@ | 8 | 2.0 |
--
-- That is inherent to 128-bit SIMD without AVX, and it is exactly what the
-- @shapes-*@ benchmark scenarios measure.
--
-- == Platform
--
-- Same as "Dynamecs.SimdArch": x86-64 only, plain SSE2 instructions
-- (@movups@ / @addps@), no AVX. A CPP guard below reports that clearly.
module Dynamecs.SimdLanes
  ( -- * Archetypes
    ArchN

    -- * Construction
  , newArchN
  , archNLanes
  , archNCapacity

    -- * Reading and writing one entity
  , readPosN
  , readVelN
  , writePosN
  , writeVelN

    -- * Bulk
  , fillVelN

    -- * The vectorised join
  , joinSimdN
  , joinSimdRange

    -- * Lane counts used by the benchmarks
  , FloatArr (..)
  , newFloatArr
  , floatArrCapacity
  , floatArrLanes
  , readFloatArr
  , writeFloatArr
  , fillFloatArr
  , addFloatArr
  , combineFloatArr
  , lanes2
  , lanes4
  , lanes8
  ) where

#if !defined(x86_64_HOST_ARCH) && !defined(i386_HOST_ARCH)
#error "Dynamecs.SimdLanes requires an x86-64 target: it uses the FloatX4# primops, which only GHC's x86 native code generator lowers to instructions. Use Dynamecs.Arch (scalar, portable) instead."
#endif

import GHC.Exts
import GHC.IO (IO(..))

-- | An archetype whose entities all have a position and a velocity of @lanes@
-- @Float@ each, stored as two contiguous float arrays.
--
-- Capacity and lane count are fixed at construction. Both arrays carry one
-- extra 16-byte vector of slack so an entity count that is not a multiple of
-- the vector width can still be processed with whole vectors.
data ArchN = ArchN
  !Int                          -- live entity count
  !Int                          -- capacity in entities
  !Int                          -- lanes per component
  !(MutableByteArray# RealWorld)  -- position: cap * lanes floats
  !(MutableByteArray# RealWorld)  -- velocity: cap * lanes floats

-- | Conventional lane counts, exported so callers do not have to pass raw ints.
lanes2, lanes4, lanes8 :: Int
lanes2 = 2
lanes4 = 4
lanes8 = 8

-- | Allocate an archetype for @n@ entities of @lanes@ floats each, zero-filled.
--
-- The slack term is 16 bytes, one SSE vector, which 'joinSimdN' relies on.
newArchN :: Int -> Int -> IO ArchN
newArchN (I# n) (I# lanes) = IO $ \s0 ->
  let nfloat = n *# lanes
      bytes = nfloat *# 4# +# 16#
  in case newAlignedPinnedByteArray# bytes 16# s0 of
       (# s1, pb #) ->
         case newAlignedPinnedByteArray# bytes 16# s1 of
           (# s2, vb #) ->
             case setByteArray# pb 0# bytes 0# s2 of
               s3 -> case setByteArray# vb 0# bytes 0# s3 of
                 s4 -> (# s4, ArchN (I# n) (I# n) (I# lanes) pb vb #)

-- | Lanes per component.
{-# INLINE archNLanes #-}
archNLanes :: ArchN -> Int
archNLanes (ArchN _ _ l _ _) = l

-- | Capacity in entities.
{-# INLINE archNCapacity #-}
archNCapacity :: ArchN -> Int
archNCapacity (ArchN _ c _ _ _) = c

-- | Read one lane of an entity's position.
{-# INLINE readLaneOf #-}
readLaneOf :: MutableByteArray# RealWorld -> Int -> Int -> Int -> IO Float
readLaneOf ba (I# lanes) (I# i) (I# lane) = IO $ \s ->
  case readFloatOffAddr# (mutableByteArrayContents# ba)
         (i *# lanes +# lane) s of
    (# s', x #) -> (# s', F# x #)

-- | Write one lane of an entity's position.
{-# INLINE writeLaneOf #-}
writeLaneOf :: MutableByteArray# RealWorld -> Int -> Int -> Int -> Float -> IO ()
writeLaneOf ba (I# lanes) (I# i) (I# lane) (F# x) = IO $ \s ->
  (# writeFloatOffAddr# (mutableByteArrayContents# ba)
       (i *# lanes +# lane) x s, () #)

-- | Read lane @l@ of an entity's position.
{-# INLINE readPosN #-}
readPosN :: ArchN -> Int -> Int -> IO Float
readPosN (ArchN _ _ lanes pb _) i l = readLaneOf pb lanes i l

-- | Read lane @l@ of an entity's velocity.
{-# INLINE readVelN #-}
readVelN :: ArchN -> Int -> Int -> IO Float
readVelN (ArchN _ _ lanes _ vb) i l = readLaneOf vb lanes i l

-- | Write lane @l@ of an entity's position.
{-# INLINE writePosN #-}
writePosN :: ArchN -> Int -> Int -> Float -> IO ()
writePosN (ArchN _ _ lanes pb _) i l = writeLaneOf pb lanes i l

-- | Write lane @l@ of an entity's velocity.
{-# INLINE writeVelN #-}
writeVelN :: ArchN -> Int -> Int -> Float -> IO ()
writeVelN (ArchN _ _ lanes _ vb) i l = writeLaneOf vb lanes i l

-- | Set every velocity lane to the same constant, covering the final partial
-- vector.
{-# INLINE fillVelN #-}
fillVelN :: ArchN -> Float -> IO ()
fillVelN (ArchN (I# n) _ (I# lanes) _ vb) (F# x) = IO $ \s0 ->
  let pa = mutableByteArrayContents# vb
      nfloat = n *# lanes
      go !(I# i) s
        | isTrue# (i >=# nfloat) = s
        | otherwise = go (I# (i +# 1#)) (writeFloatOffAddr# pa i x s)
  in (# go (I# 0#) s0, () #)

-- ---------------------------------------------------------------------------
-- Parallel joins
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- A single packed float array
-- ---------------------------------------------------------------------------

-- | One contiguous float array holding @lanes@ floats per entity, with the
-- vectorised join that operates on two of them.
--
-- "Dynamecs.SimdLanes.ArchN" bundles a position array and a velocity array
-- because that is what the benchmark needed. A store per component needs the
-- array on its own, so this is the same layout with one array instead of two.
--
-- The @c@ parameter is phantom and exists only to keep the types of two
-- same-shaped components distinct; see "Dynamecs.Component", trap 1.
data FloatArr c = FloatArr
  !Int                          -- live entity count
  !Int                          -- capacity in entities
  !Int                          -- lanes per entity
  !(MutableByteArray# RealWorld)

-- | Allocate a zero-filled array for @n@ entities of @lanes@ floats, with one
-- extra 16-byte vector of slack so a join can round the vector count up.
newFloatArr :: Int -> Int -> IO (FloatArr c)
newFloatArr (I# n) (I# lanes) = IO $ \s0 ->
  let nfloat = n *# lanes
      bytes = nfloat *# 4# +# 16#
  in case newAlignedPinnedByteArray# bytes 16# s0 of
       (# s1, b #) ->
         case setByteArray# b 0# bytes 0# s1 of
           s2 -> (# s2, FloatArr (I# n) (I# n) (I# lanes) b #)

-- | Capacity in entities.
{-# INLINE floatArrCapacity #-}
floatArrCapacity :: FloatArr c -> Int
floatArrCapacity (FloatArr _ c _ _) = c

-- | Lanes per entity.
{-# INLINE floatArrLanes #-}
floatArrLanes :: FloatArr c -> Int
floatArrLanes (FloatArr _ _ l _) = l

-- | Read lane @l@ of entity @i@.
{-# INLINE readFloatArr #-}
readFloatArr :: FloatArr c -> Int -> Int -> IO Float
readFloatArr (FloatArr _ _ (I# lanes) b) (I# i) (I# l) = IO $ \s ->
  case readFloatOffAddr# (mutableByteArrayContents# b) (i *# lanes +# l) s of
    (# s', x #) -> (# s', F# x #)

-- | Write lane @l@ of entity @i@.
{-# INLINE writeFloatArr #-}
writeFloatArr :: FloatArr c -> Int -> Int -> Float -> IO ()
writeFloatArr (FloatArr _ _ (I# lanes) b) (I# i) (I# l) (F# x) = IO $ \s ->
  (# writeFloatOffAddr# (mutableByteArrayContents# b) (i *# lanes +# l) x s, () #)

-- | Fill every lane of every entity with a constant.
{-# INLINE fillFloatArr #-}
fillFloatArr :: FloatArr c -> Float -> IO ()
fillFloatArr (FloatArr (I# n) _ (I# lanes) b) (F# x) = IO $ \s0 ->
  let pa = mutableByteArrayContents# b
      nfloat = n *# lanes
      go !(I# i) s
        | isTrue# (i >=# nfloat) = s
        | otherwise = go (I# (i +# 1#)) (writeFloatOffAddr# pa i x s)
  in (# go (I# 0#) s0, () #)

-- | @dst += src@ over two arrays of the same length, four floats per @addps@.
--
-- The loop counter is the /float offset/ and advances by 4. Keeping it as a
-- vector index and multiplying per iteration makes GHC emit @movq@ + @shlq $2@
-- on every access, which measured 8–25% slower elsewhere in this package.
{-# INLINE addFloatArr #-}
addFloatArr :: FloatArr c -> FloatArr c -> IO ()
addFloatArr (FloatArr _ _ (I# lanes) db) (FloatArr (I# n) _ _ sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        let nfloat = n *# lanes
            go !(I# off) st
              | isTrue# (off >=# nfloat) = st
              | otherwise =
                  case readFloatOffAddrAsFloatX4# s off st of
                    (# s1, vv #) ->
                      case readFloatOffAddrAsFloatX4# d off s1 of
                        (# s2, pv #) ->
                          go (I# (off +# 4#))
                             (writeFloatOffAddrAsFloatX4# d off
                                (plusFloatX4# pv vv) s2)
        in (# go (I# 0#) s0, () #)

-- | @combineFloatArr op dst src@ sets @dst += src@ under the vector operator
-- @op@, four floats per instruction.
--
-- The operator is a /parameter/, not a fixed instruction, which is what lets
-- one loop serve addition, subtraction, multiplication and division. It is
-- passed as a function so the caller's choice is resolved before the loop.
{-# INLINE combineFloatArr #-}
combineFloatArr
  :: (FloatX4# -> FloatX4# -> FloatX4#)
  -> FloatArr d -> FloatArr s -> IO ()
combineFloatArr op (FloatArr _ _ (I# lanes) db) (FloatArr (I# n) _ _ sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        let nfloat = n *# lanes
            go !(I# off) st
              | isTrue# (off >=# nfloat) = st
              | otherwise =
                  case readFloatOffAddrAsFloatX4# s off st of
                    (# s1, vv #) ->
                      case readFloatOffAddrAsFloatX4# d off s1 of
                        (# s2, pv #) ->
                          go (I# (off +# 4#))
                             (writeFloatOffAddrAsFloatX4# d off
                                (op pv vv) s2)
        in (# go (I# 0#) s0, () #)

-- | @joinSimdRange arch start end@ does @position += velocity@ for entity
-- indices in @[start, end)@.
--
-- The building block for parallel iteration: two ranges are disjoint byte
-- ranges in the same arrays, so workers need no synchronisation. Whichever
-- thread owns a range owns those bytes.
--
-- The vector part covers @min nfloat (nfloat \`roundDownTo\` 4)@ floats and a
-- scalar tail covers the rest. It is important that the loop stops at the
-- largest multiple of 4 that is @<=\ nfloat@ rather than rounding @nfloat@ up:
-- the arrays carry 16 bytes of slack at their END, so an overshoot is only
-- absorbed for the final range. For any interior range the overshoot writes the
-- first entity after @end@, which silently double-updates the boundary entity
-- when ranges run in parallel. That was a real bug: with seven ranges over a
-- 1000-entity archetype, every boundary entity came out as 2.0 instead of 1.0.
{-# INLINE joinSimdRange #-}
joinSimdRange :: ArchN -> Int -> Int -> IO ()
joinSimdRange (ArchN _ _ (I# lanes) pb vb) (I# start) (I# end) = IO $ \s0 ->
  case mutableByteArrayContents# pb of
    pa -> case mutableByteArrayContents# vb of
      va ->
        let nfloat = (end -# start) *# lanes

            base = start *# lanes

            -- Float offsets. The vector loop stops at the last whole vector at
            -- or before nfloat; the tail walks the remaining 0-3 floats. Keeping
            -- the counter in floats matters: as a vector index it makes GHC emit
            -- `movq` + `shlq $2` on every access, which measured 2.3x slower.
            nvec = nfloat -# (nfloat `remInt#` 4#)

            go !(I# off) st
              | isTrue# (off >=# nvec) = st
              | otherwise =
                  case readFloatOffAddrAsFloatX4# va (base +# off) st of
                    (# s1, vv #) ->
                      case readFloatOffAddrAsFloatX4# pa (base +# off) s1 of
                        (# s2, pv #) ->
                          go (I# (off +# 4#))
                             (writeFloatOffAddrAsFloatX4# pa (base +# off)
                                (plusFloatX4# pv vv) s2)

            -- Scalar tail: starts where the vector loop stopped, so it covers
            -- the remaining 0-3 floats and never re-runs the vector part. (An
            -- earlier version started it at 0, which applied the whole update
            -- twice and made every position 2.0 instead of 1.0.)
            tailLoop !(I# off) st
              | isTrue# (off >=# nfloat) = st
              | otherwise =
                  case readFloatOffAddr# va (base +# off) st of
                    (# s1, vv #) ->
                      case readFloatOffAddr# pa (base +# off) s1 of
                        (# s2, pv #) ->
                          tailLoop (I# (off +# 1#))
                            (writeFloatOffAddr# pa (base +# off)
                               (plusFloat# pv vv) s2)
        in (# tailLoop (I# nvec) (go (I# 0#) s0), () #)

-- | @joinSimdN arch@ does @position += velocity@ for every entity, across every
-- lane.
--
-- This is the same loop as @Dynamecs.SimdArch.joinSimd@, with the array length
-- computed from the lane count instead of hard-coded. The vector count is
-- rounded /up/ and the arrays carry 16 bytes of slack, so an entity count that
-- is not a multiple of the vector width needs no scalar tail.
{-# INLINE joinSimdN #-}
joinSimdN :: ArchN -> IO ()
joinSimdN (ArchN (I# n) _ (I# lanes) pb vb) = IO $ \s0 ->
  case mutableByteArrayContents# pb of
    pa -> case mutableByteArrayContents# vb of
      va ->
        let nfloat = n *# lanes
            -- Counter is the float offset; see the note in 'joinSimdRange'.
            go !(I# off) st
              | isTrue# (off >=# nfloat) = st
              | otherwise =
                  case readFloatOffAddrAsFloatX4# va off st of
                    (# s1, vv #) ->
                      case readFloatOffAddrAsFloatX4# pa off s1 of
                        (# s2, pv #) ->
                          go (I# (off +# 4#))
                             (writeFloatOffAddrAsFloatX4# pa off
                                (plusFloatX4# pv vv) s2)
        in (# go (I# 0#) s0, () #)
