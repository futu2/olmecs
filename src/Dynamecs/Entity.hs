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
data EntityAllocator = EntityAllocator
  { eaNext :: !(IORef Int)
  , eaFree :: !(IORef [Int])
  -- ^ A free list. A vector-backed stack would be faster under heavy churn;
  -- this is correct and churn is rare on the paths that matter.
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
{-# INLINE freeEntity #-}
freeEntity :: EntityAllocator -> Entity -> IO ()
freeEntity (EntityAllocator _ free _) (Entity e) =
  modifyIORef' free (e :)

-- | Current capacity hint.
{-# INLINE entityCapacity #-}
entityCapacity :: EntityAllocator -> IO Int
entityCapacity = readIORef . eaCapacity

