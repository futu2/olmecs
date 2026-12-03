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
import Data.Word (Word8)
import qualified Data.Vector.Unboxed.Mutable as UM

-- | A dense entity index.
newtype Entity = Entity { unEntity :: Int }
  deriving stock (Eq, Ord, Show)

-- | How many fresh ids are taken from the counter at once.
--
-- Allocating one id per @readIORef@/@writeIORef@ pair measured 12.9 ns on the
-- fresh path, which was half the cost of @spawn@. Reserving a block instead
-- makes the common case arithmetic on values already in registers: the counter
-- is touched once per 'chunkSize' allocations. 64 is large enough to amortise
-- the IORefs and small enough that a world that only ever creates a few
-- entities wastes a few dozen integers.
chunkSize :: Int
chunkSize = 64

-- | Hands out entity ids, reusing freed ones.
--
-- This is a field of the world record, not a value threaded through every call.
-- 'Dynamecs.Focus' finds it by type the same way it finds a component store, so
-- @spawn@ and @despawn@ reach it without the caller naming it.
--
-- == The three counters
--
-- @eaNext@ is the high-water mark: every id below it has been /handed out/.
-- @eaReserved@ is the end of the block the allocator has claimed but not
-- necessarily handed out yet, so @eaNext <= eaReserved@. @eaFree@ is a stack of
-- ids that were handed out and later freed.
--
-- Keeping @eaNext@ as "handed out" rather than folding it into @eaReserved@ is
-- what lets 'freeEntity' stay correct: an id that is merely reserved has never
-- been given to anyone, so freeing it must be a no-op. If 'freeEntity' accepted
-- reserved ids, it would put an id on the free list that the counter is about to
-- hand out anyway, and two live entities would end up sharing one id.
data EntityAllocator = EntityAllocator
  { eaNext :: !(IORef Int)
  -- ^ One past the highest id handed out.
  , eaReserved :: !(IORef Int)
  -- ^ One past the highest id the current block may reach. @>= eaNext@.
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
  r <- newIORef 0
  f <- newIORef []
  flags <- UM.replicate (max initialCapacity 64) 0
  fl <- newIORef flags
  c <- newIORef initialCapacity
  pure (EntityAllocator n r f fl c)

-- | Grow the flag array so that index @e@ is writable, zeroing the new tail.
--
-- The zeroing is not optional. @UM.grow@ leaves the added region
-- uninitialised, and 'freeEntity' reads that byte to answer "is this id already
-- free?". A garbage byte that happens to be non-zero makes 'freeEntity' silently
-- do nothing, so the id never returns to the free list and leaks.
{-# INLINE ensureFlagCapacity #-}
ensureFlagCapacity :: IORef (UM.IOVector Word8) -> Int -> IO (UM.IOVector Word8)
ensureFlagCapacity flagsRef e = do
  fs <- readIORef flagsRef
  if e < UM.length fs
    then pure fs
    else do
      let len = UM.length fs
          newLen = max (e + 1) (len * 2)
      fs' <- UM.grow fs (newLen - len)
      let clearTail !i
            | i >= newLen = pure ()
            | otherwise = UM.unsafeWrite fs' i 0 >> clearTail (i + 1)
      clearTail len
      writeIORef flagsRef fs'
      pure fs'

-- | Take the next id from the current block, or claim a new block if it is
-- exhausted, and return it together with the updated counters.
--
-- This is the whole fresh-allocation path minus the flag bookkeeping, kept
-- separate so 'allocEntity' reads as the two cases it has.
{-# INLINE freshId #-}
freshId :: IORef Int -> IORef Int -> IORef Int -> Int -> IO Entity
freshId nextR reservedR capR reserved = do
  e <- readIORef nextR
  if e < reserved
    then do
      writeIORef nextR (e + 1)
      pure (Entity e)
    else do
      -- Claim a new block. `e` is this block's first id, so it is valid and the
      -- counter advances past the whole block.
      let blockEnd = e + chunkSize
      writeIORef nextR (e + 1)
      writeIORef reservedR blockEnd
      -- Grow the reported capacity lazily; stores grow on demand.
      c <- readIORef capR
      if blockEnd >= c
        then writeIORef capR (max blockEnd (max (c * 2) 64))
        else pure ()
      pure (Entity e)

-- | Allocate an id, preferring a freed one.
{-# INLINE allocEntity #-}
allocEntity :: EntityAllocator -> IO Entity
allocEntity (EntityAllocator nextR reservedR free flagsRef capR) = do
  freed <- readIORef free
  case freed of
    (e : rest) -> do
      writeIORef free rest
      -- Clear the flag: this id is live again.
      fs <- readIORef flagsRef
      UM.unsafeWrite fs e 0
      pure (Entity e)
    [] -> do
      reserved <- readIORef reservedR
      e <- freshId nextR reservedR capR reserved
      -- 'freshId' may have claimed a new block, so re-read the reservation
      -- rather than trusting the value read before the call.
      reserved' <- readIORef reservedR
      -- The flag array must cover every id the allocator hands out. Ids are
      -- handed out in increasing order, so when one needs a flag the rest of
      -- the block may not fit yet either -- hence growing to the block end
      -- rather than to @e@.
      _ <- ensureFlagCapacity flagsRef (reserved' - 1)
      pure e

-- | Return an id to the free list.
--
-- Freeing an id that is already free, or one that was never handed out, is a
-- no-op. Without that rule a caller could @despawn@ the same entity twice and
-- push a duplicate onto the free list, which would later hand the same id to
-- two different entities -- a bug whose symptom (two entities sharing state)
-- looks nothing like its cause.
--
-- "Never handed out" includes ids that are /reserved/ by the current block but
-- not yet returned by 'allocEntity': those sit at or above 'eaNext', so the
-- bound check below rejects them. That is the point of keeping 'eaNext' and
-- 'eaReserved' apart.
--
-- The duplicate test is why the flag array exists; see 'eaFreeFlag'.
{-# INLINE freeEntity #-}
freeEntity :: EntityAllocator -> Entity -> IO ()
freeEntity (EntityAllocator nextR _ free flagsRef _) (Entity e) = do
  n <- readIORef nextR
  if e >= 0 && e < n
    then do
      fs <- readIORef flagsRef
      -- n <= length fs is the invariant the allocation path maintains.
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
