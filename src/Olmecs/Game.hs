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
--   cmap (\\(Velocity vx vy, Position px py) ->   -- pure group update
--          Position (px + vx) (py + vy))
--   cmapM (\\(Entity e, Health h) ->              -- effectful group update
--            setC e (Health (h - 1)))
--   total <- foldC (\\n (Health h) -> n + h) 0    -- reduce to a value
--   alive <- collectC (\\(Enemy _) -> True)  -- select entities
--   mapM_ despawn alive) w                       -- destroy, and reclaim the id
-- @
--
-- There are two iterators, split by what the body does, plus a parallel form of
-- the pure one:
--
-- * 'cmap' is pure. It reads a /component group/ and writes a component group:
--   @c -> c@ updates one store in place, @(a, b) -> a@ and @(a, b) -> b@ are
--   fused joins, and @(a, b) -> (c, d)@ writes two results. The written side is
--   whatever the lambda returns, so the order of the tuple does not encode it.
-- * 'cmapM' is effectful. Its body is @group -> System w result@, so it can do
--   IO or call 'setC'/'insertC'; returning @()@ makes it a pure observer.
-- * 'cmapPar' is 'cmap' split across RTS capabilities. It needs the threaded
--   RTS (@-threaded@ and @+RTS -N@), the world must not be mutated concurrently,
--   and only the fused shapes are actually split. There is no parallel
--   'cmapM': arbitrary effects cannot be reordered safely.
--
-- A tuple is a group of components, not a component whose value is a pair. A
-- component that really is a pair must be a @newtype@. This is what removes the
-- old shape-overloading: there is no @((a, b) -> b)@ versus pair-component
-- ambiguity, because tuples never mean single components.
--
-- 'Entity' is a virtual component: it has no store, and reading it returns the
-- id of the row the loop is already on. It can appear anywhere in a group, so
-- both @\\(Entity e, Position p) -> ...@ and @\\(Position p, Entity e) -> ...@
-- work. At least one real component is required for a group to have rows.
--
-- 'foldC' is not a second iterator: it reduces the component set to one value.
-- 'countC' is its degenerate case (and the one call that needs a type
-- application, because it takes no value to infer the component from).
-- 'collectC' filters. They all read the same dense array, so which one to
-- use is decided by the result you want, not by a choice of API.
--
-- == Naming
--
-- Operations that act on components carry a @c@ prefix or a @C@ suffix:
-- 'cmap', 'cmapM', 'getC', 'setC', 'insertC', 'deleteC', 'foldC', 'countC',
-- 'collectC', 'forMemberC'. The lifecycle and system verbs do not: 'spawn',
-- 'spawnWith', 'despawn', 'newWorld', 'runSystem'. The store-level lane
-- transform in "Olmecs.Lane" is 'Olmecs.Lane.laneMap', so it no longer competes
-- for the 'cmap' name.
--
-- == What is deliberately not here
--
-- The store-level layer ('Olmecs.Store', 'Olmecs.Component',
-- 'Olmecs.Lane') exists for code that holds a bare store and wants a
-- vectorised lane kernel -- benchmarks, mostly. A game does not need it: the
-- join form of 'cmap' already covers @position += velocity@.
--
-- The alternative engines are in their own modules:
-- 'Olmecs.Simd', 'Olmecs.SimdArch', 'Olmecs.SimdLanes',
-- 'Olmecs.Soa', 'Olmecs.Arch', 'Olmecs.World', 'Olmecs.Reactive'.
--
-- If you write a combinator that is polymorphic in the world, its constraint
-- mentions 'Olmecs.Focus.NewWorld', 'Olmecs.System.InsertAll' or
-- 'Olmecs.Focus.EachStore'. Import the module that defines the constraint in
-- that case; concrete systems never need to name them.
module Olmecs.Game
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
  , cmap
  , cmapM
  , cmapPar
  , cmapParWith
  , CMap
  , ParCMap
  , ReadGroup
  , WriteGroup
  , foldC
  , countC
  , collectC
  , forMemberC
  ) where

import Olmecs.Entity (Entity (..))
import Olmecs.Focus (NewWorld (newWorld), World)
import Olmecs.System
  ( Component
  , System
  , foldC
  , collectC
  , countC
  , deleteC
  , despawn
  , cmap
  , cmapM
  , cmapPar
  , cmapParWith
  , CMap
  , ParCMap
  , ReadGroup
  , WriteGroup
  , forMemberC
  , getC
  , insertC
  , runSystem
  , setC
  , spawn
  , spawnWith
  )
