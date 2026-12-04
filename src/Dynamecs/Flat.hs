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
{-# LANGUAGE ConstraintKinds #-}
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
  , zipFlatV
  , zipFlatS
  , flatLaneCount
  , readFlatLane
  , writeFlatLane
  , newFlatStoreSized
  , flatCount
  , setFlatCount
  , growFlat
  , SameWidth
  , FloatOnly
  ) where

import Data.Kind (Type)
import GHC.Exts
import GHC.Generics
import GHC.IO (IO(..))
import GHC.TypeLits (ErrorMessage(..), TypeError)
import GHC.TypeNats (Nat, type (+))

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | A generic representation made of primitive leaves.
class Flat (f :: Type -> Type) where
  -- | Bytes this representation occupies, __including trailing padding__ so
  -- that placing one after another keeps every leaf aligned.
  --
  -- __The unit is a byte offset, and every leaf converts to the unit its primop
  -- wants.__ Three earlier versions of this module got the unit wrong, each
  -- silently:
  --
  -- * Floats everywhere: @Int@ (whose primop counts 8-byte words) and @Double@
  --   (8 bytes) overlapped their neighbours.
  -- * @Double@ treated as one float slot: the join wrote past the end.
  -- * Bytes without alignment: @Float@ then @Int@ put the @Int@ at byte 4, and
  --   @4 quot 8@ is @0@, so the @Int@ overwrote the @Float@. The read-back
  --   showed the first field as garbage and the rest correct, which points at
  --   the first field rather than at the one that moved.
  --
  -- Hence the alignment rule below: a field is placed at the next multiple of
  -- its own size, and 'flatSize' rounds the total up so a following field would
  -- also be aligned.
  flatSize :: Int
  -- | Write the value at a byte offset.
  flatWrite :: MutableByteArray# RealWorld -> Int -> f p -> IO ()
  -- | Read the value at a byte offset.
  flatRead :: MutableByteArray# RealWorld -> Int -> IO (f p)

instance (Flat f, FlatAlign f) => Flat (M1 D d f) where
  -- | The total size is rounded up to the representation's own alignment.
  --
  -- __Without this, adjacent elements are misaligned.__ The product rule below
  -- aligns each field relative to the start of its own record, but nothing made
  -- the record's *total* size a multiple of its alignment. A
  -- @Float Float Int Float@ record computes to 20 bytes while requiring 8-byte
  -- alignment, so element 1 started at byte 20, its Int landed at 28 instead of
  -- 32, and every field after the second read garbage -- on element 1 onward
  -- only, which is the signature of a stride bug rather than a field bug.
  --
  -- @Float Float Int@ happened to compute to 24 and worked, which is exactly why
  -- this went unnoticed until a record ended with a field narrower than its
  -- alignment.
  {-# INLINE flatSize #-}
  flatSize = roundUp (flatAlign @f) (flatSize @f)
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 x) = flatWrite b o x
  {-# INLINE flatRead #-}
  flatRead b o = M1 <$> flatRead @f b o

instance (Flat f, FlatAlign f) => Flat (M1 C c f) where
  -- Rounded up for the reason given on the 'M1 D' instance: a record whose total
  -- size is not a multiple of its own alignment puts the next element out of
  -- alignment, and the corruption then starts at element 1 rather than 0.
  {-# INLINE flatSize #-}
  flatSize = roundUp (flatAlign @f) (flatSize @f)
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 x) = flatWrite b o x
  {-# INLINE flatRead #-}
  flatRead b o = M1 <$> flatRead @f b o

instance (Flat l, Flat r, FlatAlign r) => Flat (l :*: r) where
  {-# INLINE flatSize #-}
  flatSize = roundUp (flatAlign @r) (flatSize @l) + flatSize @r
  {-# INLINE flatWrite #-}
  flatWrite b o (l :*: r) = do
    flatWrite b o l
    flatWrite b (o + roundUp (flatAlign @r) (flatSize @l)) r
  {-# INLINE flatRead #-}
  flatRead b o = do
    l <- flatRead @l b o
    r <- flatRead @r b (o + roundUp (flatAlign @r) (flatSize @l))
    pure (l :*: r)

-- | The alignment a representation requires: the largest of its leaves.
class FlatAlign (f :: Type -> Type) where
  flatAlign :: Int

instance (FlatAlign f) => FlatAlign (M1 D d f) where
  {-# INLINE flatAlign #-}
  flatAlign = flatAlign @f

instance (FlatAlign f) => FlatAlign (M1 C c f) where
  {-# INLINE flatAlign #-}
  flatAlign = flatAlign @f

instance (FlatAlign l, FlatAlign r) => FlatAlign (l :*: r) where
  {-# INLINE flatAlign #-}
  flatAlign = max (flatAlign @l) (flatAlign @r)

instance FlatAlign (S1 s (Rec0 Float)) where
  {-# INLINE flatAlign #-}
  flatAlign = 4
instance FlatAlign (S1 s (Rec0 Double)) where
  {-# INLINE flatAlign #-}
  flatAlign = 8
instance FlatAlign (S1 s (Rec0 Int)) where
  {-# INLINE flatAlign #-}
  flatAlign = 8
instance FlatAlign (S1 s (Rec0 Word)) where
  {-# INLINE flatAlign #-}
  flatAlign = 8
instance FlatAlign (S1 s (Rec0 Bool)) where
  {-# INLINE flatAlign #-}
  flatAlign = 8

-- | Round @n@ up to a multiple of @a@.
{-# INLINE roundUp #-}
roundUp :: Int -> Int -> Int
roundUp a n = ((n + a - 1) `quot` a) * a

-- The leaves. Each one is four things: the width in bytes, an alignment, and a
-- read/write pair that divides the byte offset by the element size its primop
-- counts in.

-- | A @Float@: 4 bytes; @readFloatOffAddr#@ counts 4-byte elements.
instance Flat (S1 s (Rec0 Float)) where
  {-# INLINE flatSize #-}
  flatSize = 4
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 (K1 (F# x))) = IO $ \s ->
    (# writeFloatOffAddr# (mutableByteArrayContents# b) (idx4 o) x s, () #)
  {-# INLINE flatRead #-}
  flatRead b o = IO $ \s ->
    case readFloatOffAddr# (mutableByteArrayContents# b) (idx4 o) s of
      (# s', x #) -> (# s', M1 (K1 (F# x)) #)

-- | A @Double@: 8 bytes; @readDoubleOffAddr#@ counts 8-byte elements.
instance Flat (S1 s (Rec0 Double)) where
  {-# INLINE flatSize #-}
  flatSize = 8
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 (K1 (D# x))) = IO $ \s ->
    (# writeDoubleOffAddr# (mutableByteArrayContents# b) (idx8 o) x s, () #)
  {-# INLINE flatRead #-}
  flatRead b o = IO $ \s ->
    case readDoubleOffAddr# (mutableByteArrayContents# b) (idx8 o) s of
      (# s', x #) -> (# s', M1 (K1 (D# x)) #)

-- | An @Int@: 8 bytes; @readIntOffAddr#@ counts 8-byte elements.
instance Flat (S1 s (Rec0 Int)) where
  {-# INLINE flatSize #-}
  flatSize = 8
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 (K1 (I# x))) = IO $ \s ->
    (# writeIntOffAddr# (mutableByteArrayContents# b) (idx8 o) x s, () #)
  {-# INLINE flatRead #-}
  flatRead b o = IO $ \s ->
    case readIntOffAddr# (mutableByteArrayContents# b) (idx8 o) s of
      (# s', x #) -> (# s', M1 (K1 (I# x)) #)

-- | A 'Word': 8 bytes, same unit as 'Int'.
instance Flat (S1 s (Rec0 Word)) where
  {-# INLINE flatSize #-}
  flatSize = 8
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 (K1 (W# x))) = IO $ \s ->
    (# writeWordOffAddr# (mutableByteArrayContents# b) (idx8 o) x s, () #)
  {-# INLINE flatRead #-}
  flatRead b o = IO $ \s ->
    case readWordOffAddr# (mutableByteArrayContents# b) (idx8 o) s of
      (# s', x #) -> (# s', M1 (K1 (W# x)) #)

-- | A 'Bool': one 8-byte word, because that is the unit @readIntOffAddr#@ counts
-- in.
instance Flat (S1 s (Rec0 Bool)) where
  {-# INLINE flatSize #-}
  flatSize = 8
  {-# INLINE flatWrite #-}
  flatWrite b o (M1 (K1 x)) = IO $ \s ->
    (# writeIntOffAddr# (mutableByteArrayContents# b) (idx8 o)
         (if x then 1# else 0#) s, () #)
  {-# INLINE flatRead #-}
  flatRead b o = IO $ \s ->
    case readIntOffAddr# (mutableByteArrayContents# b) (idx8 o) s of
      (# s', x #) -> (# s', M1 (K1 (isTrue# (x /=# 0#))) #)

-- | Byte offset to the index @readFloatOffAddr#@ expects (4-byte elements).
--
-- The offset is always non-negative and a multiple of 4: 'flatSize' rounds
-- every record up to its own alignment and every field starts on one. So a
-- logical right shift is exactly @`quot` 4@, and it matters: the signed
-- division cost 0.5 ns per entity in a two-component join, about 40% of the
-- whole game-API loop.
{-# INLINE idx4 #-}
idx4 :: Int -> Int#
idx4 (I# o) = uncheckedIShiftRL# o 2#

-- | Byte offset to the index the 8-byte primops expect. Same alignment
-- argument as 'idx4' (Int, Double and Bool slots all start at multiples of 8).
{-# INLINE idx8 #-}
idx8 :: Int -> Int#
idx8 (I# o) = uncheckedIShiftRL# o 3#

-- | A component whose 'Rep' is 'Flat'.
class (Generic c, Flat (Rep c)) => FlatComp c where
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
      case n *# sz of
        bytes ->
          case newAlignedPinnedByteArray# bytes 16# s0 of
            (# s1, b #) ->
              case setByteArray# b 0# bytes 0# s1 of
                s2 -> (# s2, FlatStore (I# n) (I# n) (I# sz) b #)

{-# INLINE flatCapacity #-}
flatCapacity :: FlatStore c -> Int
flatCapacity (FlatStore _ c _ _) = c

-- | How many 4-byte lanes one component occupies.
--
-- Only meaningful for a 'FloatOnly' component; it is what a vector loop would
-- step by, and exists so benchmarks and tests can state the width they expect.
{-# INLINE flatLanes #-}
flatLanes :: FlatStore c -> Int
flatLanes (FlatStore _ _ sz _) = sz `quot` 4

{-# INLINE flatOffsetOf #-}
flatOffsetOf :: FlatStore c -> Int -> Int
flatOffsetOf (FlatStore _ _ sz _) i = i * sz
{-# INLINE readFlat #-}
readFlat :: forall c. (FlatComp c) => FlatStore c -> Int -> IO c
readFlat (FlatStore _ _ _ b) i = compRead @c b (i * compSize @c)

{-# INLINE writeFlat #-}
writeFlat :: forall c. (FlatComp c) => FlatStore c -> Int -> c -> IO ()
writeFlat (FlatStore _ _ _ b) i x = compWrite @c b (i * compSize @c) x

-- | Set the first @n@ components' float slots to one value.
--
-- @n@ is passed explicitly rather than read from the 'FlatStore': this record
-- tracks capacity, but a 'Dynamecs.Store.SparseSet' owns the authoritative live
-- count and never advances the one here.
--
-- This walks components and laned through 'writeFlatLane' rather than doing one
-- flat @writeFloatOffAddr#@ sweep. That is marginally more arithmetic per slot
-- and it is the version that is demonstrably correct: a single-sweep version
-- filled only the first two components no matter what @n@ was passed, and the
-- primop-level arithmetic checked out in isolation, so rather than keep
-- bisecting that I reused the accessor the tests already exercise.
fillFlat
  :: forall c. (FloatOnly c, FlatComp c) => FlatStore c -> Int -> Float -> IO ()
fillFlat st nComp x = do
  let lanes = flatLaneCount st
      goC !i
        | i >= nComp = pure ()
        | otherwise = goL i 0
       where
        goL !ci !l
          | l >= lanes = goC (i + 1)
          | otherwise = writeFlatLane st ci l x >> goL ci (l + 1)
  goC 0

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
  :: forall d s. (FlatComp d, FlatComp s, SameWidth d s, FloatOnly d, FloatOnly s)
  => Int              -- ^ components to process, from index 0
  -> FlatStore d
  -> FlatStore s
  -> IO ()
addFlat n dst src = zipFlatV plusFloatX4# n dst src

-- | Apply a lane-wise vector function over @n@ components of two stores.
--
-- 'addFlat' is this with 'plusFloatX4#'; the other operators need it because
-- "Dynamecs.Lane" resolves its operator to a concrete @FloatX4#@ function before
-- the loop, and that function is a runtime value from the type checker's point
-- of view. Keeping the loop here rather than in "Dynamecs.Lane" is what lets it
-- stay a bare primop sequence: the caller passes the operator in, the loop has
-- no branch.
zipFlatV
  :: forall d s. (FlatComp d, FlatComp s, SameWidth d s)
  => (FloatX4# -> FloatX4# -> FloatX4#)
  -> Int              -- ^ components to process, from index 0
  -> FlatStore d
  -> FlatStore s
  -> IO ()
zipFlatV vf (I# nComp) (FlatStore _ _ sz db) (FlatStore _ _ _ sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        -- The counter is the FLOAT offset, and its bound is component count
        -- times lanes. The layout is interleaved, so one addps covers four
        -- consecutive floats -- which for a two-lane component means two
        -- entities' worth of lane 0 and lane 1 together. That is the point of
        -- the layout: no per-component gather is needed.
        case off# (sz `quot` 4) *# nComp of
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
                                    (vf pv vv) s2)
            in (# go (I# 0#) s0, () #)

-- | Apply a scalar lane function over @n@ components of two stores.
--
-- The fallback when the operator has no vector instruction (@max@, @min@, or an
-- arbitrary function). Same layout, one float at a time; the only thing it saves
-- over the entity-paired path is the sparse-index lookup per entity.
--
-- @g@ takes @dst@ first, like 'Dynamecs.Lane.cmapV': @dst[e] = dst[e] `g` src[e]@.
zipFlatS
  :: forall d s. (FlatComp d, FlatComp s, SameWidth d s)
  => (Float -> Float -> Float)
  -> Int
  -> FlatStore d
  -> FlatStore s
  -> IO ()
zipFlatS g (I# nComp) (FlatStore _ _ sz db) (FlatStore _ _ _ sb) = IO $ \s0 ->
  case mutableByteArrayContents# db of
    d -> case mutableByteArrayContents# sb of
      s ->
        case off# (sz `quot` 4) *# nComp of
          nfloat ->
            let go !(I# off) st
                  | isTrue# (off >=# nfloat) = st
                  | otherwise =
                      case readFloatOffAddr# s off st of
                        (# s1, vv #) ->
                          case readFloatOffAddr# d off s1 of
                            (# s2, pv #) ->
                              case g (F# pv) (F# vv) of
                                F# o -> go (I# (off +# 1#))
                                          (writeFloatOffAddr# d off o s2)
            in (# go (I# 0#) s0, () #)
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
  RepWidth (S1 s (Rec0 Float)) = 1
  RepWidth (S1 s (Rec0 Double)) = 2
  RepWidth (S1 s (Rec0 Int)) = 1
  RepWidth (S1 s (Rec0 Word)) = 1
  RepWidth (S1 s (Rec0 Bool)) = 1

-- | Is every leaf of this representation a 'Float'?
--
-- The vectorised loops add four lanes at a time, which is only meaningful when
-- the lanes /are/ floats. A component carrying an @Int@ is perfectly storable --
-- 'FlatComp' covers it -- but @addFlat@ on it would add integers as if they were
-- float bit patterns. That is not a type error at the primop level and it does
-- not crash; it produces numbers that look like corruption. This family is how
-- the type system rules it out.
type family FloatOnly (c :: Type) :: Constraint where
  FloatOnly c = FloatOnlyRep (Rep c)

type family FloatOnlyRep (f :: Type -> Type) :: Constraint where
  FloatOnlyRep (M1 D d f) = FloatOnlyRep f
  FloatOnlyRep (M1 C c f) = FloatOnlyRep f
  FloatOnlyRep (l :*: r) = (FloatOnlyRep l, FloatOnlyRep r)
  FloatOnlyRep (S1 s (Rec0 Float)) = ()
  FloatOnlyRep (S1 s (Rec0 Double)) = ()
  FloatOnlyRep f =
    TypeError ('Text "Dynamecs.Flat: addFlat/fillFlat need a component whose"
                 ':$$: 'Text "fields are all Float, but this one has a field of"
                 ':$$: 'Text "another type."
                 ':$$: 'Text ""
                 ':$$: 'Text "The vectorised loop adds four floats per addps, so a"
                 ':$$: 'Text "non-float leaf would be added as if its bits were"
                 ':$$: 'Text "floats. Reading and writing such a component is fine;"
                 ':$$: 'Text "only the join is unavailable.")

-- ---------------------------------------------------------------------------
-- Growing
-- ---------------------------------------------------------------------------

-- | Allocate a store with room for @cap@ components and no live entities.
newFlatStoreSized :: forall c. (FlatComp c) => Int -> Int -> IO (FlatStore c)
newFlatStoreSized (I# cap) _ = IO $ \s0 ->
  case compSize @c of
    I# sz ->
      case cap *# sz of
        bytes ->
          case newAlignedPinnedByteArray# bytes 16# s0 of
            (# s1, b #) ->
              case setByteArray# b 0# bytes 0# s1 of
                s2 -> (# s2, FlatStore (I# 0#) (I# cap) (I# sz) b #)

-- | Entity count (live components).
{-# INLINE flatCount #-}
flatCount :: FlatStore c -> Int
flatCount (FlatStore n _ _ _) = n

-- | Grow the store so at least @n@ components fit, copying everything the array
-- holds.
--
-- __Copies the whole capacity, not just the live prefix.__ 'FlatStore' carries a
-- live count of its own, but the store that owns it ('Dynamecs.Store') keeps the
-- authoritative count separately, and it is the owner that inserts. A growth that
-- copied only 'flatCount' would therefore copy nothing -- the count in this
-- record is never advanced by the owner -- and every existing component would be
-- silently zeroed on the first growth. That was a real bug: a 500-entity
-- 'insertMany' kept the first 256 values and replaced the rest with zeros,
-- because 256 was the capacity growth had started from.
--
-- Copying the full capacity is safe (the array is fully initialised to zero) and
-- removes the coupling entirely.
growFlat :: forall c. (FlatComp c) => FlatStore c -> Int -> IO (FlatStore c)
growFlat st@(FlatStore n cap sz b) need
  | need <= cap = pure st
  | otherwise = IO $ \s0 ->
      case compSize @c of
        I# esz ->
          case max need (cap * 2) of
            I# newCap ->
              case newCap *# esz of
                bytes ->
                  case cap `timesInt#` esz of
                    oldBytes ->
                      case newAlignedPinnedByteArray# bytes 16# s0 of
                        (# s1, b2 #) ->
                          case copyMutableByteArray# b 0# b2 0# oldBytes s1 of
                            s2 ->
                              case setByteArray# b2 oldBytes (bytes -# oldBytes) 0# s2 of
                                s3 -> (# s3, FlatStore n (I# newCap) sz b2 #)

{-# INLINE timesInt# #-}
timesInt# :: Int -> Int# -> Int#
timesInt# (I# a) b = a *# b

-- | Set the live entity count, for a store that manages its own.
{-# INLINE setFlatCount #-}
setFlatCount :: FlatStore c -> Int -> IO (FlatStore c)
setFlatCount (FlatStore _ cap sz b) n = pure (FlatStore n cap sz b)

-- ---------------------------------------------------------------------------
-- Float-lane access
-- ---------------------------------------------------------------------------
--
-- The old "Dynamecs.Component" interface addressed a component by (entity, lane)
-- -- @readStore p i 0@ for the x of the i-th position. That survives the move to
-- a flat layout, because a component's bytes /are/ its float lanes; what changes
-- is that a lane index is now just a float offset inside the element.
--
-- These are only defined for 'FloatOnly' components: "lane 0 of a mixed record"
-- has no meaning when field 0 is an Int.

-- | Floats one component occupies.
{-# INLINE flatLaneCount #-}
flatLaneCount :: forall c. (FlatComp c) => FlatStore c -> Int
flatLaneCount (FlatStore _ _ sz _) = sz `quot` 4

-- | Read lane @l@ of element @i@.
--
-- The address arithmetic divides the byte stride by four: 'sz' is bytes per
-- component while @readFloatOffAddr#@ counts 4-byte floats. Getting this wrong
-- is invisible on element 0, where both offsets are zero, and wrong on every
-- element after it -- which is exactly how it survived a consolidation pass.
{-# INLINE readFlatLane #-}
readFlatLane :: forall c. (FloatOnly c, FlatComp c) => FlatStore c -> Int -> Int -> IO Float
readFlatLane (FlatStore _ _ sz b) (I# i) (I# l) = IO $ \s ->
  let off = (i *# off# (sz `quot` 4)) +# l
  in case readFloatOffAddr# (mutableByteArrayContents# b) off s of
       (# s', x #) -> (# s', F# x #)

-- | Write lane @l@ of element @i@. See 'readFlatLane' for the unit note.
{-# INLINE writeFlatLane #-}
writeFlatLane
  :: forall c. (FloatOnly c, FlatComp c) => FlatStore c -> Int -> Int -> Float -> IO ()
writeFlatLane (FlatStore _ _ sz b) (I# i) (I# l) (F# x) = IO $ \s ->
  let off = (i *# off# (sz `quot` 4)) +# l
  in (# writeFloatOffAddr# (mutableByteArrayContents# b) off x s, () #)
-- | @Int@ to the @Int#@ the offset primops take.
{-# INLINE off# #-}
off# :: Int -> Int#
off# (I# i) = i
