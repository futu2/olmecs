{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A SIMD-accelerated archetype: the only dynamecs storage that is both
-- entity-matched and fast.
--
-- == Platform requirements, and what happens where they are not met
--
-- The 128-bit @FloatX4#@ primops this module uses are lowered by GHC's x86
-- native code generator. The generated instructions are @movups@ and @addps@
-- — plain SSE2, and nothing else. Verified by disassembling this module's
-- output: no @vaddps@, no @ymm@, no @vzeroupper@.
--
-- That matters for portability in both directions:
--
--   * __SSE2 is guaranteed on any x86-64 CPU.__ It is part of the System V
--     AMD64 ABI, so a 64-bit x86 machine that cannot run SSE2 cannot run the
--     operating system either. There is no "x86-64 without SSE2" to worry
--     about, and no "AVX2-only" CPU (AVX2 is a superset of SSE2).
--
--   * __GHC does not emit AVX or AVX-512 from these primops__, and exposes no
--     @-march@ / @-msse@ flag to change that. So a binary built on a modern
--     machine will not fault on an older one. The cost is that it also does
--     not take advantage of wider registers; 'plusFloatX4#' is 128-bit by
--     definition.
--
--   * __This module is x86-only.__ The primops exist on other targets with
--     different names and widths (NEON on aarch64, for instance), so this
--     module's code would not compile there. A CPP guard below turns that into
--     one readable error instead of a wall of "primop not in scope". Other
--     dynamecs storages ("Dynamecs.Store", "Dynamecs.Arch", "Dynamecs.Soa")
--     are portable and remain available.
--
-- If you need to run on ARM today, use 'Dynamecs.Arch.forEachPair' (entity-
-- matched, scalar, portable) or 'Dynamecs.Soa.joinSoa'. They are slower than
-- this module on x86 but have no platform restriction.

-- == Why this exists
--
-- "Dynamecs.Simd" ships 'Dynamecs.Simd.join2', which is very fast (0.131
-- ns\/visited) but only works on /index-aligned/ arrays: element @i@ of one
-- array must be the same entity as element @i@ of the other. That is not what
-- an ECS query does. Measured against an entity-matched join, dynamecs' sparse
-- set is 3.4 ns\/visited against hecs' 0.52 — six times slower.
--
-- This module fixes that the way an archetype does: /every entity in the
-- archetype has every component of that archetype/, stored contiguously. A
-- query is then a dense loop with no entity lookup, which is both
-- entity-matched (correct ECS semantics) and vectorisable.
--
-- == Layout
--
-- Two entities per 128-bit vector, because a two-lane component is 8 bytes:
--
-- > pos vector = [ e0.x, e0.y, e1.x, e1.y ]
-- > vel vector = [ e0.dx, e0.dy, e1.dx, e1.dy ]
--
-- One @addps@ updates two entities' whole component. Four bytes of slack per
-- array let an odd entity count process its final, half-used vector without
-- reading past the end.
--
-- == Measured
--
-- Real @ecs_bench@ @pos_vel@ workload, 1000 entities with both components,
-- 2000 updates, process pinned to one core, best of 8 runs:
--
-- | implementation | ns\/visited | semantics |
-- |---|---|---|
-- | **'joinSimd' (this module)** | **0.127** | entity-matched (archetype) |
-- | hecs 0.11 @query@ | 0.516 | entity-matched |
-- | 'Dynamecs.Arch.forEachPair' (scalar archetype) | 1.560 | entity-matched |
-- | 'Dynamecs.Store.forEachJoin' (sparse set) | 3.371 | entity-matched |
--
-- So this is the storage that actually beats hecs — by 4x — while doing the
-- same job hecs does. The scalar archetype is 2.9x slower than hecs and the
-- sparse set 6.5x slower; SIMD is what closes that gap, because an archetype's
-- arrays are already contiguous and aligned.

#if !defined(x86_64_HOST_ARCH) && !defined(i386_HOST_ARCH)
#error "Dynamecs.SimdArch requires an x86-64 target: it uses the FloatX4# primops, which only GHC's x86 native code generator lowers to instructions. Use Dynamecs.Arch (scalar, portable) or Dynamecs.Soa instead, or guard this import with #if defined(x86_64_HOST_ARCH)."
#endif

module Dynamecs.SimdArch
  ( -- * Archetypes
    Arch2

    -- * Construction
  , newArch2
  , arch2Capacity

    -- * Reading and writing one entity
  , readPos2
  , readVel2
  , writePos2
  , writeVel2

    -- * Bulk
  , fillVel2

    -- * The vectorised join
  , joinSimd
  ) where

import GHC.Exts
import GHC.IO (IO(..))

-- | An archetype whose entities all have @Position@ and @Velocity@, each two
-- floats, stored as two contiguous arrays.
--
-- Capacity is fixed at construction. Both arrays carry one extra 16-byte vector
-- of slack so an odd entity count can be processed with whole vectors.
data Arch2 = Arch2
  !Int                          -- live entity count
  !Int                          -- capacity in entities
  !(MutableByteArray# RealWorld)  -- position: cap * 2 floats, 16-byte aligned
  !(MutableByteArray# RealWorld)  -- velocity: cap * 2 floats, 16-byte aligned

-- | Allocate an archetype with room for @n@ entities, zero-filled.
--
-- Both arrays get 16 bytes of slack beyond @n * 8@ bytes, which 'joinSimd'
-- relies on.
newArch2 :: Int -> IO Arch2
newArch2 (I# n) = IO $ \s0 ->
  let bytes = n *# 8# +# 16#
  in case newAlignedPinnedByteArray# bytes 16# s0 of
       (# s1, pb #) ->
         case newAlignedPinnedByteArray# bytes 16# s1 of
           (# s2, vb #) ->
             case setByteArray# pb 0# bytes 0# s2 of
               s3 -> case setByteArray# vb 0# bytes 0# s3 of
                 s4 -> (# s4, Arch2 (I# n) (I# n) pb vb #)

-- | Capacity in entities.
{-# INLINE arch2Capacity #-}
arch2Capacity :: Arch2 -> Int
arch2Capacity (Arch2 _ c _ _) = c

-- | Read an entity's @Position@ as @(x, y)@. The index must be in range.
{-# INLINE readPos2 #-}
readPos2 :: Arch2 -> Int -> IO (Float, Float)
readPos2 (Arch2 _ _ pb _) (I# i) = IO $ \s0 ->
  let pa = mutableByteArrayContents# pb
      off = i *# 2#
  in case readFloatOffAddr# pa off s0 of
       (# s1, x #) ->
         case readFloatOffAddr# pa (off +# 1#) s1 of
           (# s2, y #) -> (# s2, (F# x, F# y) #)

-- | Read an entity's @Velocity@.
{-# INLINE readVel2 #-}
readVel2 :: Arch2 -> Int -> IO (Float, Float)
readVel2 (Arch2 _ _ _ vb) (I# i) = IO $ \s0 ->
  let va = mutableByteArrayContents# vb
      off = i *# 2#
  in case readFloatOffAddr# va off s0 of
       (# s1, x #) ->
         case readFloatOffAddr# va (off +# 1#) s1 of
           (# s2, y #) -> (# s2, (F# x, F# y) #)

-- | Write an entity's @Position@.
{-# INLINE writePos2 #-}
writePos2 :: Arch2 -> Int -> (Float, Float) -> IO ()
writePos2 (Arch2 _ _ pb _) (I# i) (F# x, F# y) = IO $ \s0 ->
  let pa = mutableByteArrayContents# pb
      off = i *# 2#
  in case writeFloatOffAddr# pa off x s0 of
       s1 -> (# writeFloatOffAddr# pa (off +# 1#) y s1, () #)

-- | Write an entity's @Velocity@.
{-# INLINE writeVel2 #-}
writeVel2 :: Arch2 -> Int -> (Float, Float) -> IO ()
writeVel2 (Arch2 _ _ _ vb) (I# i) (F# x, F# y) = IO $ \s0 ->
  let va = mutableByteArrayContents# vb
      off = i *# 2#
  in case writeFloatOffAddr# va off x s0 of
       s1 -> (# writeFloatOffAddr# va (off +# 1#) y s1, () #)

-- | Set every velocity to a constant, covering the final partial vector.
{-# INLINE fillVel2 #-}
fillVel2 :: Arch2 -> (Float, Float) -> IO ()
fillVel2 (Arch2 (I# n) _ _ vb) (F# x, F# y) = IO $ \s0 ->
  let va = mutableByteArrayContents# vb
      nfloat = n *# 2#
      go !(I# i) s
        | isTrue# (i >=# nfloat) = s
        | otherwise = go (I# (i +# 2#))
            (writeFloatOffAddr# va (i +# 1#) y (writeFloatOffAddr# va i x s))
  in (# go (I# 0#) s0, () #)

-- | @joinSimd arch@ does @position += velocity@ for every entity.
--
-- This is the entity-matched, vectorised query: since every entity in the
-- archetype has both components, there is no lookup and no per-entity branch.
-- Two entities are updated per @addps@.
--
-- The vector count is rounded /up/ and the arrays carry 16 bytes of slack, so
-- an odd entity count is handled without a scalar tail. Measured at 0.127
-- ns\/visited against hecs' 0.516 on the @pos_vel@ workload.
{-# INLINE joinSimd #-}
joinSimd :: Arch2 -> IO ()
joinSimd (Arch2 (I# n) _ pb vb) = IO $ \s0 ->
  case mutableByteArrayContents# pb of
    pa -> case mutableByteArrayContents# vb of
      va ->
        let nfloat = n *# 2#
            -- vectors needed to cover all floats, rounded up
            nvec = (nfloat +# 3#) `quotInt#` 4#
            go !(I# v) st
              | isTrue# (v >=# nvec) = st
              | otherwise = go (I# (v +# 1#)) (one (I# v) st)
            one (I# v) st =
              let off = v *# 4#
              in case readFloatOffAddrAsFloatX4# va off st of
                   (# s1, vv #) ->
                     case readFloatOffAddrAsFloatX4# pa off s1 of
                       (# s2, pv #) ->
                         writeFloatOffAddrAsFloatX4# pa off (plusFloatX4# pv vv) s2
        in (# go (I# 0#) s0, () #)
