{-# LANGUAGE DerivingStrategies #-}

-- | Entities are dense integer handles.
--
-- dynamecs allocates ids from a free list, like hecs and EnTT. The public
-- 'Entity' is a @newtype@ over 'Int' for type safety; internally stores keep
-- the raw @Int@ in unboxed vectors, so an entity list is contiguous memory.
module Dynamecs.Entity
  ( Entity (..)
  , EntityAllocator
  , newEntityAllocator
  , allocEntity
  , freeEntity
  , entityCapacity
  ) where

import Data.IORef
import Data.Word (Word8)
import qualified Data.Vector.Unboxed.Mutable as UM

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
  -- ^ Freed ids, most recently freed first. A stack, so allocation is a pop.
  , eaFreeFlag :: !(IORef (UM.IOVector Word8))
  -- ^ @1@ when the id is currently in 'eaFree'. This exists only so that
  -- 'freeEntity' can answer "already free?" in O(1).
  --
  -- It used to be @notElem freed@ against the list, which is O(n) per call and
  -- therefore O(n^2) to free n entities. That was not theoretical: freeing
  -- 1,000 ids measured 2.5 us/entity, 16,000 measured 41 us/entity -- linear in
  -- the free-list length, exactly as the scan predicts. Since 'despawn' frees
  -- an id, every game that destroyed entities paid it. A byte per allocated id
  -- fixes it.
  , eaCapacity :: !(IORef Int)
  }

newEntityAllocator :: Int -> IO EntityAllocator
newEntityAllocator initialCapacity = do
  n <- newIORef 0
  f <- newIORef []
  flags <- UM.replicate (max initialCapacity 64) 0
  fl <- newIORef flags
  c <- newIORef initialCapacity
  pure (EntityAllocator n f fl c)

-- | Grow the flag array so that index @e@ is writable.
{-# INLINE ensureFlagCapacity #-}
ensureFlagCapacity :: IORef (UM.IOVector Word8) -> Int -> IO (UM.IOVector Word8)
ensureFlagCapacity flagsRef e = do
  fs <- readIORef flagsRef
  if e < UM.length fs
    then pure fs
    else do
      let len = UM.length fs
      fs' <- UM.grow fs (max (e + 1) (len * 2) - len)
      writeIORef flagsRef fs'
      pure fs'

-- | Allocate an id, preferring a freed one.
{-# INLINE allocEntity #-}
allocEntity :: EntityAllocator -> IO Entity
allocEntity (EntityAllocator next free flagsRef cap) = do
  freed <- readIORef free
  case freed of
    (e : rest) -> do
      writeIORef free rest
      -- Clear the flag: this id is live again.
      fs <- readIORef flagsRef
      UM.unsafeWrite fs e 0
      pure (Entity e)
    [] -> do
      e <- readIORef next
      writeIORef next (e + 1)
      -- grow the reported capacity lazily; stores grow on demand
      c <- readIORef cap
      if e >= c then writeIORef cap (max (c * 2) 64) else pure ()
      -- The flag array must cover every id the allocator hands out, because
      -- 'freeEntity' writes to it without a further growth check.
      fs <- ensureFlagCapacity flagsRef e
      UM.unsafeWrite fs e 0
      pure (Entity e)

-- | Return an id to the free list.
--
-- Freeing an id that is already free, or one that was never handed out, is a
-- no-op. Without that rule a caller could @despawn@ the same entity twice and
-- push a duplicate onto the free list, which would later hand the same id to
-- two different entities -- a bug whose symptom (two entities sharing state)
-- looks nothing like its cause.
--
-- The duplicate test is why the flag array exists; see 'eaFreeFlag'.
{-# INLINE freeEntity #-}
freeEntity :: EntityAllocator -> Entity -> IO ()
freeEntity (EntityAllocator next free flagsRef _) (Entity e) = do
  n <- readIORef next
  if e >= 0 && e < n
    then do
      fs <- readIORef flagsRef
      -- n <= length fs is the invariant 'allocEntity' maintains.
      already <- UM.unsafeRead fs e
      if already /= 0
        then pure ()
        else do
          UM.unsafeWrite fs e 1
          old <- readIORef free
          writeIORef free (e : old)
    else pure ()

-- | Current capacity hint.
{-# INLINE entityCapacity #-}
entityCapacity :: EntityAllocator -> IO Int
entityCapacity = readIORef . eaCapacity
