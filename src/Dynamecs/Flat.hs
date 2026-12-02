{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Stores built from a component's 'Generic' shape, with no 'U.Unbox' instance.
--
-- == The problem this removes
--
-- Every component needed a @U.Unbox@ instance: about twenty lines per component,
-- and for a two-float record it could not be derived without giving up the SIMD
-- storage, because @StorageOf@ keys on the 'Generic' shape and a tuple-backed
-- newtype looks like one field.
--
-- That is the loudest remaining ergonomic gap against apecs, where
-- @makeWorld@ generates the instances. dynamecs has no Template Haskell by
-- choice, so the question is whether the instances can be avoided rather than
-- generated.
--
-- == The answer
--
-- They can, because a store does not need to know that a component is
-- @Unbox@ -- it needs to know /how wide it is/ and /where its primitive leaves
-- are/. Both follow from 'Generic':
--
-- * 'FlatSize' recurses over 'Rep' and adds up the leaf widths.
-- * 'FlatWrite' / 'FlatRead' recurse the same way, writing each leaf at its
--   byte offset.
--
-- A component that is a product of primitives is therefore storable with /zero/
-- instances, and its bytes lie in the same flat layout the SIMD array already
-- wants -- so vectorisation is not lost, it becomes the default.
--
-- == What is not settled here
--
-- Only 'Float' leaves are handled, which is what the packed storage stores. A
-- component with an 'Int' or 'Double' field is not 'Flat', and the error is a
-- missing instance rather than silent corruption. Widening it is mechanical
-- (one more leaf instance per primitive) but not done.
--
-- This module is additive: nothing in "Dynamecs.Component" or
-- "Dynamecs.System" uses it yet.
module Dynamecs.Flat
  ( Flat
  , FlatComp (..)
  , flatSize
  , flatRead
  , flatWrite

    -- * Stores
  , FlatStore
  , newFlatStore
  , flatCapacity
  , flatLanes
  , readFlat
  , writeFlat
  , fillFlat
  , addFlat
  , SameWidth
  ) where

import Data.Kind (Type)
import GHC.Exts
import GHC.Generics
import GHC.IO (IO(..))
import GHC.TypeNats (Nat, type (+))

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | A generic representation made of primitive leaves.
--
-- Recurses over metadata (transparent), products (sum of child sizes), and
-- 'Float' leaves (4 bytes each). The same walk is used for size, read and
-- write, so they cannot disagree -- which is the failure a hand-written layout
-- tends to have.
class Flat (f :: Type -> Type) where
  -- | Floats this representation occupies.
  --
  -- __The unit throughout this class is a float index, not a byte offset.__
  -- Using bytes makes entity 0 work and every other entity silently read and
  -- write the wrong four bytes -- which is how the first version of this module
  -- segfaulted at 4095 entities while passing at 0. The primops
  -- (@readFloatOffAddr#@, @writeFloatOffAddr#@) take a float index; keep the
  -- layout in the same unit and the conversion happens exactly once, in
  -- 'newFlatStore', where bytes are needed for allocation.
  flatSize :: Int
  -- | Write the value at a float offset.
  flatWrite :: MutableByteArray# RealWorld -> Int -> f p -> IO ()
  -- | Read a value at a float offset.
  flatRead :: MutableByteArray# RealWorld -> Int -> IO (f p)

instance (Flat f) => Flat (M1 D d f) where
  {-# INLINE flatSize #-}
  flatSize = flatSize @f
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 x) = flatWrite b o x
  {-# INLINE flatRead #-}
  flatRead b o = M1 <$> flatRead @f b o

instance (Flat f) => Flat (M1 C c f) where
  {-# INLINE flatSize #-}
  flatSize = flatSize @f
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 x) = flatWrite b o x
  {-# INLINE flatRead #-}
  flatRead b o = M1 <$> flatRead @f b o

instance (Flat l, Flat r) => Flat (l :*: r) where
  {-# INLINE flatSize #-}
  flatSize = flatSize @l + flatSize @r
  {-# INLINE flatWrite #-}
  flatWrite b o (l :*: r) = do
    flatWrite b o l
    flatWrite b (o + flatSize @l) r
  {-# INLINE flatRead #-}
  flatRead b o = do
    l <- flatRead @l b o
    r <- flatRead @r b (o + flatSize @l)
    pure (l :*: r)

-- | A @Float@ field: four bytes, one @movss@.
instance Flat (S1 s (Rec0 Float)) where
  {-# INLINE flatSize #-}
  flatSize = 1   -- one float, not four bytes; the offset unit is a float index
  {-# INLINE flatWrite #-}
  flatWrite (b :: MutableByteArray# RealWorld) (o :: Int) (M1 (K1 (F# x))) =
    IO $ \s -> (# writeFloatOffAddr# (mutableByteArrayContents# b) (off# o) x s, () #)
  {-# INLINE flatRead #-}
  flatRead (b :: MutableByteArray# RealWorld) (o :: Int) =
    IO $ \s ->
      case readFloatOffAddr# (mutableByteArrayContents# b) (off# o) s of
        (# s', x #) -> (# s', M1 (K1 (F# x)) #)

-- | @Int@ to the @Int#@ the offset primops take.
{-# INLINE off# #-}
off# :: Int -> Int#
off# (I# i) = i

-- | A component whose 'Rep' is 'Flat'.
class FlatComp c where
  compSize :: Int
  compWrite :: MutableByteArray# RealWorld -> Int -> c -> IO ()
  compRead :: MutableByteArray# RealWorld -> Int -> IO c

instance (Generic c, Flat (Rep c)) => FlatComp c where
  {-# INLINE compSize #-}
  compSize = flatSize @(Rep c)
  {-# INLINE compWrite #-}
  compWrite b o = flatWrite b o . from
  {-# INLINE compRead #-}
  compRead b o = to <$> flatRead @(Rep c) b o

-- ---------------------------------------------------------------------------
-- The store
-- ---------------------------------------------------------------------------

-- | @n@ components of a component type, packed contiguously.
--
-- Capacity and width are fixed at construction; the @c@ parameter is phantom so
-- two same-shaped components get distinct types, the same trap
-- "Dynamecs.Component" documents.
data FlatStore c = FlatStore
  !Int                            -- live entity count
  !Int                            -- capacity in entities
  !Int                            -- bytes per component
  !(MutableByteArray# RealWorld)

-- | Allocate a zero-filled store for @n@ entities.
--
-- __The size has to be forced to @Int#@ before the allocation primop, not left
-- as a @let@ binding.__ Written the obvious way --
--
-- > let bytes = n *# off# sz in case newAlignedPinnedByteArray# bytes ... 
--
-- this segfaults from about 1000 entities upward while working fine below it,
-- which is the worst shape a bug can have: it looks like a size limit. The size
-- is computed from a class method, so the @let@ leaves a thunk where the primop
-- requires a strict @Int#@, and the allocation reads whatever is at that
-- address. Forcing through a @case@ is what fixes it. Cost real debugging time;
-- do not "simplify" it back into a let.
newFlatStore :: forall c. (FlatComp c) => Int -> IO (FlatStore c)
newFlatStore (I# n) = IO $ \s0 ->
  case compSize @c of
    I# sz ->
      case n *# sz *# 4# of   -- bytes = entities * floats-per-component * 4
        bytes ->
          case newAlignedPinnedByteArray# bytes 16# s0 of
            (# s1, b #) ->
              case setByteArray# b 0# bytes 0# s1 of
                s2 -> (# s2, FlatStore (I# n) (I# n) (I# sz) b #)

{-# INLINE flatCapacity #-}
flatCapacity :: FlatStore c -> Int
flatCapacity (FlatStore _ c _ _) = c

-- | Floats per component, which is the lane count a vector loop would use.
{-# INLINE flatLanes #-}
flatLanes :: FlatStore c -> Int
flatLanes (FlatStore _ _ sz _) = sz

{-# INLINE flatOffsetOf #-}
flatOffsetOf :: FlatStore c -> Int -> Int
flatOffsetOf (FlatStore _ _ sz _) i = i * sz

{-# INLINE readFlat #-}
readFlat :: forall c. (FlatComp c) => FlatStore c -> Int -> IO c
readFlat st@(FlatStore _ _ _ b) i = compRead @c b (flatOffsetOf st i)

{-# INLINE writeFlat #-}
writeFlat :: forall c. (FlatComp c) => FlatStore c -> Int -> c -> IO ()
writeFlat st@(FlatStore _ _ _ b) i x = compWrite @c b (flatOffsetOf st i) x

-- | Set every component's bytes to the same float pattern.
-- | Set every float in the store to the same value.
--
-- The size is forced through a @case@ for the reason spelled out on
-- 'newFlatStore': a @let@ binding leaves a thunk where a primop wants a strict
-- @Int#@, and that produced a segfault above about 1000 entities.
fillFlat :: FlatStore c -> Float -> IO ()
fillFlat (FlatStore (I# n) _ sz b) (F# x) = IO $ \s0 ->
  case sz of
    I# lanes ->
      case n *# lanes of
        nfloat ->
          let pa = mutableByteArrayContents# b
              go !(I# i) s
                | isTrue# (i >=# nfloat) = s
                | otherwise = go (I# (i +# 1#)) (writeFloatOffAddr# pa i x s)
          in (# go (I# 0#) s0, () #)

-- | @dst += src@, element-wise, over two stores.
--
-- __The two stores may hold different component types.__ That is not a
-- convenience: @position += velocity@ is exactly two different components of the
-- same width, and requiring them to share a type would make the one loop this
-- module exists for impossible to express. What matters is that both are flat
-- float layouts of the same width, which 'SameWidth' states.
--
-- The bytes are already in the arrangement @addps@ wants, so this is
-- 'Dynamecs.SimdLanes.addFloatArr'\'s loop with the length taken from the
-- component width. That is the point of the layout: the vectorised join is not
-- an optimisation bolted on, it is what the storage is.
addFlat
  :: forall d s. (FlatComp d, FlatComp s, SameWidth d s)
  => FlatStore d -> FlatStore s -> IO ()
addFlat (FlatStore _ _ sz db) (FlatStore (I# n) _ _ sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        case sz of
          I# lanes ->
            case n *# lanes of
              nfloat ->
                let go !(I# off) st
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

-- | Two component types with the same flat width.
--
-- This is what makes @addFlat@ usable for @position += velocity@: the two sides
-- are different components, but the loop is only well defined if their byte
-- layouts are the same size. A type-level equality rather than a runtime check,
-- so a width mismatch is a compile error.
-- | Two component types with the same flat width.
--
-- This is what makes @addFlat@ usable for @position += velocity@: the two sides
-- are different components, but the loop is only well defined if their byte
-- layouts are the same size. Stated as a type-level equality on the computed
-- width, so a mismatch is a compile error rather than a wrong loop.
--
-- Note that this deliberately does /not/ require the component types to be
-- equal. An earlier version did, and it made the one case the module exists for
-- inexpressible.
type SameWidth d s = (FlatComp d, FlatComp s, FlatWidth d ~ FlatWidth s)

-- | The byte width of a component, as a type-level 'Nat'.
type family FlatWidth (c :: Type) :: Nat where
  FlatWidth c = RepWidth (Rep c)

type family RepWidth (f :: Type -> Type) :: Nat where
  RepWidth (M1 D d f) = RepWidth f
  RepWidth (M1 C c f) = RepWidth f
  RepWidth (l :*: r) = RepWidth l + RepWidth r
  RepWidth (S1 s (Rec0 Float)) = 4
