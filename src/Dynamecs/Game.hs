-- | The game-facing API: one world, one system monad, and the verbs a game
-- needs.
--
-- This module exists because the package grew several storage engines and a
-- store-level layer beside the sparse-set world, and a module that re-exported
-- all of it made the everyday API look three times larger than it is. Everything
-- here is the standard path; everything else is reachable from its own module
-- when you actually want it.
--
-- == The three concepts
--
-- @
-- type GameWorld = World '[Position, Velocity, Health]   -- a world is a type-level list
-- type System w a = ReaderT w IO a                       -- a system is IO that can read the world
-- runSystem :: System w a -> w -> IO a                   -- once, in main
-- @
--
-- A component is any @Generic@ product of primitive fields with
-- @deriving (Generic)@ on it; there are no instances to write. 'newWorld'
-- builds the stores and the entity allocator from that list.
--
-- == The verbs
--
-- @
-- w  <- newWorld \@GameWorld 65536 64
-- e  <- spawn (Position 0 0, Velocity 1 0)        -- one to nine components
-- e2 <- spawnWith (Tag 1)
-- runSystem (do
--   p <- getC e                                  -- read a component
--   setC e (Position 1 1)                        -- overwrite it
--   insertC e (Health 10)                        -- add a component
--   deleteC e                                    -- remove a component
--   each (\\(Velocity vx vy, Position px py) ->   -- iterate / join / write back
--           Position (px + vx) (py + vy))
--   total <- foldC (\\n (Health h) -> n + h) 0    -- reduce to a value
--   alive <- collectWhereC (\\(Enemy _) -> True)  -- select entities
--   mapM_ despawn alive) w                       -- destroy, and reclaim the id
-- @
--
-- 'each' is the only iterator. The shape of the lambda picks the traversal:
-- a component to component updates in place, a component to @System w ()@ is an
-- effect, @Entity -> c -> System w ()@ also hands over the id, and a tuple
-- @(a, b) -> b@ is a fused join that writes the second component back.
--
-- 'foldC' is not a second iterator: it reduces the component set to one value.
-- 'countC' is its degenerate case (and the one call that needs a type
-- application, because it takes no value to infer the component from).
-- 'collectWhereC' filters. They all read the same dense array, so which one to
-- use is decided by the result you want, not by a choice of API.
--
-- == Naming
--
-- Operations whose signature is parameterised by a component type carry a @C@
-- suffix: 'getC', 'setC', 'insertC', 'deleteC', 'foldC', 'countC',
-- 'collectWhereC', 'forMemberC'.
--
-- 'each' is the one name without it, and the rule says why: its signature is
-- @Each w f => f -> System w ()@, where no component type appears at all -- the
-- lambda supplies them. It is also the only iterator, so its name should not
-- look like one variant of a set. (The obvious alternative, @cmap@, is already
-- the store-level lane kernel in "Dynamecs.Lane", and renaming the iterator to
-- it would make the two collide in an unqualified import.)
--
-- == What is deliberately not here
--
-- The store-level layer ('Dynamecs.Store', 'Dynamecs.Component',
-- 'Dynamecs.Lane') exists for code that holds a bare store and wants a
-- vectorised lane kernel -- benchmarks, mostly. A game does not need it: the
-- join form of 'each' already covers @position += velocity@.
--
-- The alternative engines are in their own modules:
-- 'Dynamecs.Simd', 'Dynamecs.SimdArch', 'Dynamecs.SimdLanes',
-- 'Dynamecs.Soa', 'Dynamecs.Arch', 'Dynamecs.World', 'Dynamecs.Reactive'.
--
-- If you write a combinator that is polymorphic in the world, its constraint
-- mentions 'Dynamecs.Focus.NewWorld', 'Dynamecs.System.InsertAll' or
-- 'Dynamecs.Focus.EachStore'. Import the module that defines the constraint in
-- that case; concrete systems never need to name them.
module Dynamecs.Game
  ( -- * Worlds
    World
  , newWorld

    -- * Systems
  , System
  , runSystem
  , Component

    -- * Entities
  , Entity (..)
  , spawn
  , spawnWith
  , despawn

    -- * Components of an existing entity
  , getC
  , setC
  , insertC
  , deleteC

    -- * Iteration and queries
  , each
  , foldC
  , countC
  , collectWhereC
  , forMemberC
  ) where

import Dynamecs.Entity (Entity (..))
import Dynamecs.Focus (NewWorld (newWorld), World)
import Dynamecs.System
  ( Component
  , System
  , foldC
  , collectWhereC
  , countC
  , deleteC
  , despawn
  , each
  , forMemberC
  , getC
  , insertC
  , runSystem
  , setC
  , spawn
  , spawnWith
  )
