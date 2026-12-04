{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Component groups: the shape of a @cmap@ / @cmapM@ query.
--
-- A group is either a real component, 'Entity' (a virtual component that reads
-- the current row's id), or a tuple of groups. Tuples are the component-group
-- spelling: @(Position, Velocity)@ means \"both components\", not a component
-- whose value is a pair. A component that really is a pair must be wrapped in a
-- @newtype@; making tuples mean groups is what removes the old @mapC@ ambiguity
-- between @((a, b) -> b)@ and a pair-valued component.
--
-- __Entity is virtual.__ It has no store and no array: 'groupSource' returns
-- @Nothing@ for it, and 'readAligned' echoes back the entity id the loop is
-- already holding. That is the same design as apecs' @EntityStore@, and it is
-- why a group must contain at least one real component to be iterable.
--
-- The two classes are deliberately separate: a query reads a group and writes a
-- group, and @()@ is the unit of the write side (an effectful @cmapM@ that
-- returns @()@). 'Entity' has a 'ReadGroup' instance but no 'WriteGroup'
-- instance, so writing an entity id is a compile error.
module Olmecs.Group
  ( ReadGroup (..)
  , WriteGroup (..)
  , Source (..)
  ) where

import qualified Data.Vector.Unboxed.Mutable as UM

import Olmecs.Entity (Entity (..))
import Olmecs.Focus (Component, storeOf)
import Olmecs.Store
  ( entityAndSlotArrays
  , liveCount
  , readDense
  , slotOf
  , storeId
  , writeDense
  )

-- | The dense entity array and live count of the store that drives a query.
--
-- Kept in one record because every group method needs the same three things,
-- and because the alignment check compares each participating store against
-- this one prefix. The id lets the source store skip comparing itself.
data Source = Source
  { srcId :: !Int
  , srcDense :: !(UM.IOVector Int)
  , srcCount :: !Int
  }

-- | Read a component group. The first real component in the tuple drives the
-- traversal; 'Entity' elements are filled in from the current row.
class ReadGroup w g where
  -- | The store to iterate, or 'Nothing' if the group has no stored component.
  groupSource :: w -> IO (Maybe Source)

  -- | Does every stored component in the group have the same dense order as the
  -- source for the source's prefix? @True@ for 'Entity'.
  groupAligned :: w -> Source -> IO Bool

  -- | Does this entity have every component in the group? Used only on the
  -- non-aligned path.
  groupExists :: w -> Int -> IO Bool

  -- | Read at dense index @i@ (valid only when 'groupAligned' is true), with the
  -- entity id available for 'Entity'.
  readAligned :: w -> Int -> Int -> IO g

  -- | Read by looking each component up from the entity id.
  readPaired :: w -> Int -> Int -> IO g

-- | Write a component group. @()@ is the no-op group, which is what makes
-- @cmapM@ with a side-effecting body work without a separate @cmapM_@.
class WriteGroup w g where
  -- | Can this group be written at the source's dense index? @True@ for @()@.
  writeGroupAligned :: w -> Source -> IO Bool
  writeAligned :: w -> Int -> Int -> g -> IO ()
  writePaired :: w -> Int -> Int -> g -> IO ()

-- ---------------------------------------------------------------------------
-- A single stored component
-- ---------------------------------------------------------------------------

-- | The same dense-prefix check for both reading and writing. A store is
-- trivially aligned with itself, which is the common case (@(a, b) -> b@): the
-- id check skips an O(n) walk.
{-# INLINE componentAligned #-}
componentAligned :: forall w c. (Component w c) => w -> Source -> IO Bool
componentAligned w src = do
  let ss = storeOf @w @c w
  if storeId ss == srcId src
    then pure True
    else do
      (_, de) <- entityAndSlotArrays ss
      n <- liveCount ss
      if n < srcCount src
        then pure False
        else samePrefix (srcDense src) de (srcCount src)

{-# INLINE samePrefix #-}
samePrefix :: UM.IOVector Int -> UM.IOVector Int -> Int -> IO Bool
samePrefix a b n = go 0
 where
  go !i
    | i >= n = pure True
    | otherwise = do
        x <- UM.unsafeRead a i
        y <- UM.unsafeRead b i
        if x == y then go (i + 1) else pure False

instance {-# OVERLAPPABLE #-} (Component w c) => ReadGroup w c where
  {-# INLINE groupSource #-}
  groupSource w = do
    let ss = storeOf @w @c w
    (_, de) <- entityAndSlotArrays ss
    n <- liveCount ss
    pure (Just (Source (storeId ss) de n))

  {-# INLINE groupAligned #-}
  groupAligned = componentAligned @w @c

  {-# INLINE groupExists #-}
  groupExists w e = do
    slot <- slotOf (storeOf @w @c w) e
    pure (slot >= 0)

  {-# INLINE readAligned #-}
  readAligned w i _ = readDense (storeOf @w @c w) i

  {-# INLINE readPaired #-}
  readPaired w _ e = do
    let ss = storeOf @w @c w
    slot <- slotOf ss e
    if slot < 0
      then error "Olmecs.Group: readPaired on an entity that does not have the component"
      else readDense ss slot

instance {-# OVERLAPPABLE #-} (Component w c) => WriteGroup w c where
  {-# INLINE writeGroupAligned #-}
  writeGroupAligned = componentAligned @w @c

  {-# INLINE writeAligned #-}
  writeAligned w i _ x = writeDense (storeOf @w @c w) i x

  {-# INLINE writePaired #-}
  writePaired w _ e x = do
    let ss = storeOf @w @c w
    slot <- slotOf ss e
    -- A component the entity does not have is left alone: cmap updates, it does
    -- not insert. Use insertC when the goal is to add one.
    if slot < 0 then pure () else writeDense ss slot x

-- ---------------------------------------------------------------------------
-- Entity, the virtual component
-- ---------------------------------------------------------------------------

instance ReadGroup w Entity where
  {-# INLINE groupSource #-}
  groupSource _ = pure Nothing

  {-# INLINE groupAligned #-}
  groupAligned _ _ = pure True

  {-# INLINE groupExists #-}
  groupExists _ _ = pure True

  {-# INLINE readAligned #-}
  readAligned _ _ e = pure (Entity e)

  {-# INLINE readPaired #-}
  readPaired _ _ e = pure (Entity e)

-- ---------------------------------------------------------------------------
-- Tuples are component groups
-- ---------------------------------------------------------------------------

instance {-# OVERLAPPING #-} (ReadGroup w a, ReadGroup w b) => ReadGroup w (a, b) where
  {-# INLINE groupSource #-}
  groupSource w = do
    ma <- groupSource @w @a w
    case ma of
      Just s -> pure (Just s)
      Nothing -> groupSource @w @b w

  {-# INLINE groupAligned #-}
  groupAligned w src =
    (&&) <$> groupAligned @w @a w src <*> groupAligned @w @b w src

  {-# INLINE groupExists #-}
  groupExists w e =
    (&&) <$> groupExists @w @a w e <*> groupExists @w @b w e

  {-# INLINE readAligned #-}
  readAligned w i e =
    (,) <$> readAligned @w @a w i e <*> readAligned @w @b w i e

  {-# INLINE readPaired #-}
  readPaired w i e =
    (,) <$> readPaired @w @a w i e <*> readPaired @w @b w i e

instance
  {-# OVERLAPPING #-}
  (ReadGroup w a, ReadGroup w b, ReadGroup w c) =>
  ReadGroup w (a, b, c)
  where
  {-# INLINE groupSource #-}
  groupSource w = groupSource @w @(a, (b, c)) w

  {-# INLINE groupAligned #-}
  groupAligned w src = groupAligned @w @(a, (b, c)) w src

  {-# INLINE groupExists #-}
  groupExists w e = groupExists @w @(a, (b, c)) w e

  {-# INLINE readAligned #-}
  readAligned w i e = do
    (a, (b, c)) <- readAligned @w @(a, (b, c)) w i e
    pure (a, b, c)

  {-# INLINE readPaired #-}
  readPaired w i e = do
    (a, (b, c)) <- readPaired @w @(a, (b, c)) w i e
    pure (a, b, c)

instance
  {-# OVERLAPPING #-}
  (ReadGroup w a, ReadGroup w b, ReadGroup w c, ReadGroup w d) =>
  ReadGroup w (a, b, c, d)
  where
  {-# INLINE groupSource #-}
  groupSource w = groupSource @w @(a, (b, (c, d))) w

  {-# INLINE groupAligned #-}
  groupAligned w src = groupAligned @w @(a, (b, (c, d))) w src

  {-# INLINE groupExists #-}
  groupExists w e = groupExists @w @(a, (b, (c, d))) w e

  {-# INLINE readAligned #-}
  readAligned w i e = do
    (a, (b, (c, d))) <- readAligned @w @(a, (b, (c, d))) w i e
    pure (a, b, c, d)

  {-# INLINE readPaired #-}
  readPaired w i e = do
    (a, (b, (c, d))) <- readPaired @w @(a, (b, (c, d))) w i e
    pure (a, b, c, d)

instance {-# OVERLAPPING #-} (WriteGroup w a, WriteGroup w b) => WriteGroup w (a, b) where
  {-# INLINE writeGroupAligned #-}
  writeGroupAligned w src =
    (&&) <$> writeGroupAligned @w @a w src <*> writeGroupAligned @w @b w src

  {-# INLINE writeAligned #-}
  writeAligned w i e (a, b) =
    writeAligned @w @a w i e a >> writeAligned @w @b w i e b

  {-# INLINE writePaired #-}
  writePaired w i e (a, b) =
    writePaired @w @a w i e a >> writePaired @w @b w i e b

instance
  {-# OVERLAPPING #-}
  (WriteGroup w a, WriteGroup w b, WriteGroup w c) =>
  WriteGroup w (a, b, c)
  where
  {-# INLINE writeGroupAligned #-}
  writeGroupAligned w src = writeGroupAligned @w @(a, (b, c)) w src

  {-# INLINE writeAligned #-}
  writeAligned w i e (a, b, c) = writeAligned @w @(a, (b, c)) w i e (a, (b, c))

  {-# INLINE writePaired #-}
  writePaired w i e (a, b, c) = writePaired @w @(a, (b, c)) w i e (a, (b, c))

instance
  {-# OVERLAPPING #-}
  (WriteGroup w a, WriteGroup w b, WriteGroup w c, WriteGroup w d) =>
  WriteGroup w (a, b, c, d)
  where
  {-# INLINE writeGroupAligned #-}
  writeGroupAligned w src = writeGroupAligned @w @(a, (b, (c, d))) w src

  {-# INLINE writeAligned #-}
  writeAligned w i e (a, b, c, d) =
    writeAligned @w @(a, (b, (c, d))) w i e (a, (b, (c, d)))

  {-# INLINE writePaired #-}
  writePaired w i e (a, b, c, d) =
    writePaired @w @(a, (b, (c, d))) w i e (a, (b, (c, d)))

-- | The unit write group: an effectful @cmapM@ whose body returns @()@.
instance WriteGroup w () where
  {-# INLINE writeGroupAligned #-}
  writeGroupAligned _ _ = pure True

  {-# INLINE writeAligned #-}
  writeAligned _ _ _ _ = pure ()

  {-# INLINE writePaired #-}
  writePaired _ _ _ _ = pure ()
