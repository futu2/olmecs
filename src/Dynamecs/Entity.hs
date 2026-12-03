{-# LANGUAGE DerivingStrategies #-}

-- | Entities are dense integer handles.
--
-- dynamecs allocates ids from a free list, like hecs and EnTT. The public
-- 'Entity' is a @newtype@ over 'Int' for type safety; internally stores keep
-- the raw 'Int' in unboxed vectors, so an entity list is contiguous memory.
module Dynamecs.Entity
  ( Entity (..)
  , EntityAllocator
  , newEntityAllocator
  , allocEntity
  , freeEntity
  , entityCapacity
  ) where

import Data.IORef

-- | A dense entity index.
newtype Entity = Entity { unEntity :: Int }
  deriving stock (Eq, Ord, Show)

-- | Hands out entity ids, reusing freed ones.
--
-- This is a field of the world record, not a value threaded through every call.
-- 'Dynamecs.Focus' finds it by type the same way it finds a component store, so
-- @spawn@ and @despawn@ reach it without the caller naming it.
data EntityAllocator = EntityAllocator
  { eaNext :: !(IORef Int)
  , eaFree :: !(IORef [Int])
  -- ^ Freed ids, most recently freed first. A list rather than a set because it
  -- is bounded by the number of dead entities, and because the membership test
  -- below is what makes a double @despawn@ harmless.
  , eaCapacity :: !(IORef Int)
  }

newEntityAllocator :: Int -> IO EntityAllocator
newEntityAllocator initialCapacity = do
  n <- newIORef 0
  f <- newIORef []
  c <- newIORef initialCapacity
  pure (EntityAllocator n f c)

-- | Allocate an id, preferring a freed one.
{-# INLINE allocEntity #-}
allocEntity :: EntityAllocator -> IO Entity
allocEntity (EntityAllocator next free cap) = do
  freed <- readIORef free
  case freed of
    (e : rest) -> writeIORef free rest >> pure (Entity e)
    [] -> do
      e <- readIORef next
      writeIORef next (e + 1)
      -- grow the reported capacity lazily; stores grow on demand
      c <- readIORef cap
      if e >= c then writeIORef cap (max (c * 2) 64) else pure ()
      pure (Entity e)

-- | Return an id to the free list.
--
-- Freeing an id that is already free, or one that was never handed out, is a
-- no-op. Without that rule a caller could @despawn@ the same entity twice and
-- push a duplicate onto the free list, which would later hand the same id to
-- two different entities -- a bug whose symptom (two entities sharing state)
-- looks nothing like its cause.
{-# INLINE freeEntity #-}
freeEntity :: EntityAllocator -> Entity -> IO ()
freeEntity (EntityAllocator next free _) (Entity e) = do
  n <- readIORef next
  freed <- readIORef free
  if e >= 0 && e < n && e `notElem` freed
    then writeIORef free (e : freed)
    else pure ()

-- | Current capacity hint.
{-# INLINE entityCapacity #-}
entityCapacity :: EntityAllocator -> IO Int
entityCapacity = readIORef . eaCapacity
