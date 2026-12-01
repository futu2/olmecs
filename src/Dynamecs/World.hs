{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | A world of archetypes, queried by component type.
--
-- == What this adds over "Dynamecs.Component"
--
-- "Dynamecs.Component" gives one @Store@ per component and a @cmap@ that walks
-- a /pair/ of them. That is the whole story only when the world has one
-- component set. A real world has several: an entity with @Position@ and
-- @Velocity@ lives in a different archetype from one with @Position@ alone.
--
-- This module makes the archetypes visible as a single thing:
--
-- > w <- newArchWorld
-- > a <- addArchetype' w (maskOf [posId, velId])
-- >                   (position <- newStore @Position 1000
--                    velocity <- newStore @Velocity 1000
--                    pure (position, velocity))
-- > forArchetypes w (maskOf [posId, velId]) $ \(p, v) ->
-- >     cmap p v $ \(Velocity vx vy) (Position px py) -> Position (px+vx) (py+vy)
--
-- The mask test decides which archetypes a query touches; the callback then
-- runs the /vectorised or general/ transform inside each one. Query selection
-- is the mask walk from "Dynamecs.BroadPhase", which costs one @and@ plus one
-- compare per archetype — measured flat at 17–19 ns from 1 to 63 archetypes.
--
-- == Component ids
--
-- A mask is a 64-bit word, so a world can address at most 64 distinct component
-- types. 'componentId' allocates them; the bound is checked rather than
-- silently wrapping, because a dropped bit makes two archetypes
-- indistinguishable and the resulting corruption is silent.
--
-- == The plan is compiled, not rebuilt
--
-- 'compileQuery' returns a plan the caller keeps. Building the matched list per
-- call measured 30.7 ns of a 38.9 ns query, which at 100 visited entities is
-- 16% of the whole per-entity budget. Compile once, then 'runQuery' per frame.
-- Adding an archetype invalidates a plan; the type cannot enforce that, so the
-- contract is: add every archetype, then compile.
module Dynamecs.World
  ( -- * Worlds
    ArchWorld

    -- * Construction
  , newArchWorld
  , componentId

    -- * Query selection
  , ArchQuery
  , compileQuery
  , runQuery
  , querySize

    -- * Registration

    -- * One-off selection
  , forArchetypes
  , addArchetypeTo
  ) where

import Data.IORef

import Dynamecs.BroadPhase

-- | A world: a registry of archetypes plus the next free component id.
data ArchWorld a = ArchWorld
  { wRegistry :: !(Registry a)
  , wNextId :: !(IORef Word)
  }

-- | An empty world.
newArchWorld :: IO (ArchWorld a)
newArchWorld = ArchWorld <$> newRegistry <*> newIORef 0

-- | Allocate the next component id.
--
-- Errors rather than wrapping at 64, because a wrapped id makes two components
-- share a mask bit and every query touching one then touches the other.
componentId :: ArchWorld a -> IO Int
componentId w = do
  n <- readIORef (wNextId w)
  if n >= 64
    then error "Dynamecs.World.componentId: a world can address at most 64 \
               \component types, because a mask is one 64-bit word"
    else do
      writeIORef (wNextId w) (n + 1)
      pure (fromIntegral n)

-- | Register an archetype holding @n@ entities of the given component set.
--
-- The mask is built from component ids the caller allocated earlier with
-- 'componentId'.
addArchetypeTo :: ArchWorld a -> Mask -> Int -> a -> IO ()
addArchetypeTo w = addArchetype (wRegistry w)

-- | A compiled query: the archetypes whose component set contains the wanted
-- one.
newtype ArchQuery a = ArchQuery (Plan a)

-- | Compile a query. Call after every archetype is registered.
compileQuery :: ArchWorld a -> Mask -> IO (ArchQuery a)
compileQuery w want = ArchQuery <$> compilePlan (wRegistry w) want

-- | How many archetypes the query visits.
querySize :: ArchQuery a -> Int
querySize (ArchQuery p) = planSize p

-- | Run @k@ on every archetype the query selects.
runQuery :: ArchQuery a -> (a -> IO ()) -> IO ()
runQuery (ArchQuery p) k = runPlan p k

-- | One-off query without keeping the plan. Rebuilds the matched list each
-- call, so prefer 'compileQuery' + 'runQuery' in a loop.
--
-- This is why the two-step form exists: measured 30.7 ns of a 38.9 ns query is
-- list construction, so a per-frame query using this form pays it every frame.
forArchetypes :: ArchWorld a -> Mask -> (a -> IO ()) -> IO ()
forArchetypes w want k = forMatching (wRegistry w) want k
