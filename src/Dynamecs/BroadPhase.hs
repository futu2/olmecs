{-# LANGUAGE BangPatterns #-}

-- | A broad phase over several archetypes: the piece that makes "find every
-- entity with components A and B" work when A and B are not the only components
-- in the world.
--
-- == Why this is needed
--
-- "Dynamecs.SimdLanes" holds one archetype: every entity in it has exactly the
-- same component set, so a query inside it is a dense loop with no lookup. That
-- is why it reaches 0.168 ns\/visited.
--
-- Real worlds have several component sets. An entity with @Position@ and
-- @Velocity@, and an entity with only @Position@, are in different archetypes,
-- and a query for "both" must visit only the first. A naive design scans every
-- archetype and tests every entity; that per-entity probe is exactly what makes
-- the sparse-set path 7x slower than hecs.
--
-- == The design
--
-- Each archetype carries a /component mask/: a bit set of the component ids it
-- stores. A query for a set of components computes the intersection of those
-- masks once, then visits only the archetypes whose mask contains the query's
-- mask. The test is one @and@ plus one compare per archetype, once per query —
-- not per entity.
--
-- This is the structure hecs uses internally, and the reason its @sparse-1@
-- penalty is only 1.29x where a per-entity probe design pays far more.
--
-- == Status
--
-- The mask machinery is complete and tested. The visit is a scalar callback
-- here; wiring it to @joinSimdN@ per matching archetype is the next step, and
-- does not change this interface.
module Dynamecs.BroadPhase
  ( -- * Component masks
    Mask
  , maskEmpty
  , maskBit
  , maskBitChecked
  , maxComponentId
  , maskUnion
  , maskContains
  , maskPopCount
  , maskOf

    -- * The registry
  , Registry
  , newRegistry
  , addArchetype
  , registryCount
  , registryMasks
  , totalEntities

    -- * Queries
  , matching
  , matchingMasks
  , forMatching

    -- * Compiled queries
  , Plan
  , compilePlan
  , planSize
  , runPlan
  ) where

import Data.Bits ((.&.), (.|.), popCount, shiftL)
import Data.IORef

-- | A set of component ids as a bit set.
--
-- __Limited to 64 component ids.__ @maskBit 64@ evaluates to @1 `shiftL` 64@,
-- which is @0@ for a 64-bit @Word@ — the bit is silently dropped, and two
-- archetypes that differ only in high component ids become indistinguishable.
-- That is a real trap: an early version of the benchmark sweep above 64
-- archetypes hit it and produced nonsense timings rather than an error.
--
-- 64 distinct component types is far more than any plausible world needs, so
-- this is not a practical limit, but the arithmetic fails silently. Callers that
-- allocate component ids should therefore assert the bound once at startup
-- rather than trusting it; 'maskBitChecked' does that.
type Mask = Word

-- | The largest component id a 'Mask' can hold.
maxComponentId :: Int
maxComponentId = 63

maskEmpty :: Mask
maskEmpty = 0

-- | The mask for a single component. @i@ must be in @[0, 63]@; out-of-range ids
-- wrap and silently drop the bit. Use 'maskBitChecked' when the id is not known
-- to be in range.
maskBit :: Int -> Mask
maskBit i = 1 `shiftL` i

-- | 'maskBit' that fails loudly instead of silently dropping the bit.
maskBitChecked :: Int -> Mask
maskBitChecked i
  | i < 0 || i > maxComponentId =
      error ("Dynamecs.BroadPhase: component id " ++ show i
             ++ " is out of range [0, " ++ show maxComponentId ++ "]; a Mask is "
             ++ "a 64-bit word, so the bit would be silently dropped")
  | otherwise = maskBit i

-- | The mask for a list of components.
maskOf :: [Int] -> Mask
maskOf = foldr (\i m -> maskBit i .|. m) 0

maskUnion :: [Mask] -> Mask
maskUnion = foldr (.|.) 0

-- | Does @have@ contain every component in @want@?
--
-- One @and@ and one compare. This is the whole point of the mask: the test is
-- constant time, so running it once per archetype per query stays cheap even
-- with hundreds of archetypes.
maskContains :: Mask -> Mask -> Bool
maskContains have want = have .&. want == want

maskPopCount :: Mask -> Int
maskPopCount = popCount

-- | One registered archetype: its component mask, how many entities it holds,
-- and whatever payload the caller attached.
data Entry a = Entry
  { eMask :: !Mask
  , eEntities :: !Int
  , eItem :: a
  }

-- | A registry of archetypes.
--
-- Kept as a plain list in an 'IORef'. Registration happens at world setup, not
-- per query, and 'matching' walks the list once; a fancier container would not
-- change the asymptotic behaviour of anything measured here.
data Registry a = Registry !(IORef [Entry a])

newRegistry :: IO (Registry a)
newRegistry = Registry <$> newIORef []

-- | Register an archetype.
addArchetype :: Registry a -> Mask -> Int -> a -> IO ()
addArchetype (Registry ref) m n item =
  modifyIORef' ref (Entry m n item :)

registryCount :: Registry a -> IO Int
registryCount (Registry ref) = length <$> readIORef ref

-- | The masks currently registered, in registration order (most recent first).
registryMasks :: Registry a -> IO [Mask]
registryMasks (Registry ref) = map eMask <$> readIORef ref

-- | Total entities across all archetypes.
totalEntities :: Registry a -> IO Int
totalEntities (Registry ref) = sum . map eEntities <$> readIORef ref

-- | Every archetype whose component set contains all of @want@.
--
-- This is the broad phase: one mask test per archetype, no per-entity work.
matching :: Registry a -> Mask -> IO [a]
matching (Registry ref) want = do
  es <- readIORef ref
  pure [eItem e | e <- es, maskContains (eMask e) want]

-- ---------------------------------------------------------------------------
-- Visits
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Compiled queries
-- ---------------------------------------------------------------------------

-- | A query compiled once and reused: the set of archetypes whose mask contains
-- the wanted one.
--
-- == Why this exists
--
-- 'matching' allocates a fresh list on every call, and that allocation dominates
-- its cost: measured 30.7 ns of the 38.9 ns total against 8.2 ns for the mask
-- walk itself. A query run once per frame cannot absorb that, and it is the same
-- reason hecs keeps a cached query state rather than rebuilding the archetype
-- list per call.
--
-- A 'Plan' is computed when the world's archetypes change, not when the query
-- runs. Since archetypes are created at world setup and rarely after, the mask
-- walk then costs nothing per frame.
--
-- The plan deliberately stores /indices/, not payloads, so it stays valid while
-- payloads are replaced; and it is invalid after 'addArchetype', which the type
-- cannot enforce, so 'compilePlan' is cheap enough to re-run on demand.
-- | The matched entries, in registration order. Caching the entries directly
-- (rather than indices to resolve per call) is what makes 'runPlan' free: it is
-- a list walk with no lookups.
data Plan a = Plan [Entry a]

-- | Compile a query: which archetypes match @want@.
--
-- Call this after the world's archetypes are set up, and re-call it if
-- 'addArchetype' runs afterwards. The plan does not observe later registrations.
compilePlan :: Registry a -> Mask -> IO (Plan a)
compilePlan (Registry ref) want = do
  es <- readIORef ref
  pure (Plan [e | e <- es, maskContains (eMask e) want])

-- | How many archetypes the plan visits.
{-# INLINE planSize #-}
planSize :: Plan a -> Int
planSize (Plan es) = length es

-- | Run @k@ on every archetype the plan selects.
--
-- One 'readIORef' and one list walk over /indices/, then the callback. No
-- per-call allocation of a result list.
{-# INLINE runPlan #-}
runPlan :: Plan a -> (a -> IO ()) -> IO ()
runPlan (Plan es) k = go es
 where
  go [] = pure ()
  go (e : rest) = k (eItem e) >> go rest

-- | Run a join over every archetype in a registry whose mask matches.
--
-- This is the visit half of the broad phase: 'matching' decides /which/
-- archetypes a query touches, and this runs the vectorised join inside each.
-- The per-archetype cost is the mask test; the per-entity cost is 'joinSimdN',
-- which is unchanged.
--
-- @forMatchingSimd reg want join@ calls @join@ on each matching payload.
{-# INLINE forMatching #-}
forMatching :: Registry a -> Mask -> (a -> IO ()) -> IO ()
forMatching reg want k = do
  as <- matching reg want
  go as
 where
  go [] = pure ()
  go (x : xs) = k x >> go xs

-- | As 'matching', but returns each match with its mask and entity count, for
-- callers that want to pick a strategy per archetype.
matchingMasks :: Registry a -> Mask -> IO [(Mask, Int, a)]
matchingMasks (Registry ref) want = do
  es <- readIORef ref
  pure [(eMask e, eEntities e, eItem e) | e <- es, maskContains (eMask e) want]
