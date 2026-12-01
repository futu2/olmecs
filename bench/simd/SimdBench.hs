{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -O2 #-}

-- | SIMD on GHC's native code generator, without LLVM.
--
-- GHC's @GHC.Exts@ exposes 128-bit vector primops and the NCG lowers them to
-- real @addps@ \/ @addpd@ \/ (on 9.14) @paddd@. No LLVM backend, no C, no FFI.
--
-- == Layout
--
-- Four entities per vector, one array per lane:
--
-- > px vector = [ e0.x, e1.x, e2.x, e3.x ]
-- > vx vector = [ e0.dx, e1.dx, e2.dx, e3.dx ]
-- > one addps = four entities, one lane
--
-- == The two things that decide whether this is fast
--
-- 1. __Addressing.__ The loop counter is an @Int#@ in the primops' own offset
--    unit (floats), advancing by 4 per vector. Keep a vector index and multiply
--    by 4 per access instead, and GHC emits @movq@ + @shlq@ each time: the loop
--    costs 2.3x more.
--
-- 2. __Binary layout.__ This is not a property of the source. The same file,
--    compiled twice from disk, is stable; but the measured time moves between
--    0.15 and 0.30 ns\/visited depending on where the loop lands in the object
--    file, because the loop straddles cache lines differently. This file is
--    kept deliberately small for that reason, and 'scripts/bench-simd.sh'
--    rebuilds with varying padding and reports the spread.
--
-- == Measured
--
-- With the fixed code below, eight alternating runs each on a quiet machine:
--
-- | compiler | ns\/visited |
-- |---|---|
-- | **GHC 9.14.1** | **0.152** |
-- | GHC 9.12.3 | 0.294 |
-- | hecs 0.11 query | 0.517 |
--
-- GHC 9.14 is ~1.9x faster than 9.12 on this exact loop. Do not trust a single
-- build's number for either; see the note above.
module Main (main) where

import Data.List (sort)
import Data.Maybe (listToMaybe)
import qualified Data.Time.Clock as Clock
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Text.Printf (printf)
import GHC.Exts
import GHC.IO (IO(..))

nEntity :: Int
nEntity = 1000

-- | One timed kernel: 2000 updates over 1000 entities (250 vectors x 4).
--
-- There is deliberately no `aligned :: Bool` parameter: an earlier version had
-- one, and GHC duplicated the kernel for each branch, which put the hot copy at
-- a different alignment on different compilers and produced a spurious 2x
-- "regression" between GHC 9.12 and 9.14. One code path, one loop.
kio :: IO Float
kio = IO $ \s0 ->
  case newAlignedPinnedByteArray# 8000# 16# s0 of
    (# s1, pb #) ->
      case newAlignedPinnedByteArray# 8000# 16# s1 of
        (# s2, vb #) ->
          case mutableByteArrayContents# pb of
            !pa -> case mutableByteArrayContents# vb of
              !va ->
                let fill !(I# i) st
                      | isTrue# (i >=# 2000#) = st
                      | otherwise = fill (I# (i +# 4#))
                          (writeFloatOffAddrAsFloatX4# va i (broadcastFloatX4# 1.0#) st)
                    step st =
                      let go !(I# off) s'
                            | isTrue# (off >=# 2000#) = s'
                            | otherwise =
                                case readFloatOffAddrAsFloatX4# va off s' of
                                  (# s1', vv #) ->
                                    case readFloatOffAddrAsFloatX4# pa off s1' of
                                      (# s2', pv #) ->
                                        go (I# (off +# 4#))
                                           (writeFloatOffAddrAsFloatX4# pa off
                                              (plusFloatX4# pv vv) s2')
                      in go (I# 0#) st
                    run !(I# r) st
                      | isTrue# (r >=# 2000#) = st
                      | otherwise = run (I# (r +# 1#)) (step st)
                in case fill (I# 0#) s2 of
                     s3 -> case run (I# 0#) s3 of
                             s4 -> case readFloatOffAddr# pa 0# s4 of
                                     (# s5, c #) -> (# s5, F# c #)

main :: IO ()
main = do
  -- warm up, then 8 timed runs of the whole kernel
  _ <- kio
  ns <- mapM (\_ -> do t0 <- getNs
                       _ <- kio
                       t1 <- getNs
                       pure (t1 - t0)) [1 .. 8 :: Int]
  ck <- kio
  case listToMaybe (sort ns) of
    Just v -> printf "%.3f ns/visited  (%.0f us/call, checksum %.0f)\n"
                (v / 2000 / fromIntegral nEntity)
                (v / 1000)
                (ck :: Float)
    Nothing -> pure ()
 where
  getNs = do
    c <- Clock.getCurrentTime
    pure (realToFrac (utcTimeToPOSIXSeconds c) * 1e9 :: Double)
