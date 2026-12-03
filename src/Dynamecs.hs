-- | dynamecs: a fast, generic entity-component-system.
--
-- == Design
--
-- Two decisions carry the performance:
--
-- 1. __Sparse-set storage.__ A component store is a pair of arrays with the
--    live components packed at the front, so enumerating the entities that have
--    a component is a freeze of a contiguous prefix rather than a rebuild of a
--    member list. (This is the hecs/EnTT design.)
--
-- 2. __Fused iteration.__ Queries walk the dense component array directly
--    instead of calling a per-entity class method, so the loop compiles to
--    straight-line array access with no dictionary dispatch.
--
-- There is no Template Haskell and no @Component@ class. A world is a list of
-- component types; a component is any unboxed type the world has a store for,
-- and the store is found by type at compile time.
--
-- > type GameWorld = World '[Position, Velocity]
-- >
-- > step :: System GameWorld ()
-- > step = each (\(Velocity v, Position p) -> p + v)
module Dynamecs
  ( -- * Entities
    Entity (..)
  , EntityAllocator
  , newEntityAllocator
  , allocEntity
  , freeEntity

    -- * Stores
  , SparseSet
  , newSparseSet
  , defaultCapacity
  , insert
  , insertMany
  , delete
  , getComponent
  , member
  , size
  , members
  , denseComponents
  , forEach
  , forEachWith
  , mapInPlace
  , getFrom
  , insertInto
  , forEachJoin

    -- * Flat storage
    -- | See "Dynamecs.Flat". A store whose layout comes from the component's
    -- 'Generic' shape, so no @Unbox@ instance is needed. This is what the
    -- default store uses; the exports are here for code that wants the raw
    -- arrays.
  , FlatStore
  , newFlatStore
  , flatCount
  , flatCapacity
  , flatLanes
  , readFlat
  , writeFlat
  , fillFlat
  , addFlat
  , FlatComp (..)
  , Flat (..)
  , FloatOnly
  , getMany
  , getManyInto

    -- * Worlds
    -- | A world is a list of component types -- @type GameWorld = World
    -- \'[Position, Velocity]@ -- and nothing else. The entity allocator is part
    -- of 'World', so it is built by 'newWorld' rather than declared; a store is
    -- found by type, so no field names it.
  , World (..)
  , HasStore (..)
  , HasAlloc (..)
  , NewWorld (..)
  , EachStore (..)
  , StoreOps (..)
  , focusStore
  , CountC

    -- * Systems
    -- | A system is @ReaderT world IO@. The world handle is read-only; the
    -- arrays behind the stores are not.
  , System
  , Component
  , runSystem
  , each
  , Each (..)
  , forMember
  , forEachWithStore
  , collectWhere
  , cfold
  , count
  , askWorld
  , withStore
  , spawn
  , spawnWith
  , spawnWith2
  , InsertAll
  , despawn
  , insertC
  , deleteC
  , getC
  , setC

    -- * Reactive stores
    -- | See "Dynamecs.Reactive". A wrapper that fires a callback on every write.
    -- The plain 'Store' path has no hook and pays nothing for this.
  , Reaction (..)
  , noReaction
  , ReactiveStore
  , newReactiveStore
  , baseStore
  , readReactive
  , writeReactive
  , setReaction
  , getReaction
  , withReaction
  , printer
  , counter

    -- * Archetype collections
    --
    -- "Dynamecs.World" provides several archetypes queried by component type.
    -- Its @World@ type is deliberately /not/ re-exported here, because this
    -- module already exports a different @World@ (the sparse-set one, whose
    -- name is used far more often); two meanings for one name would make every
    -- program importing both ambiguous. Import "Dynamecs.World" for it, or use
    -- these functions unqualified.
  , newArchWorld
  , componentId
  , ArchQuery
  , compileQuery
  , runQuery
  , querySize
  , forArchetypes
  , addArchetypeTo

    -- * Unified component stores
    -- | See "Dynamecs.Component". One @Store c@ for every component, and exactly
    -- one representation behind it: a sparse set whose dense array is laid out
    -- from the component's 'Generic' shape.
    --
    -- There is no storage to choose any more, which is why there is no type
    -- family here to choose one.
  , Store (..)
  , newStore
  , storeCapacity
  , storeLanes
  , storeSize
  , readStore
  , writeStore
  , fillStore
  , readComp
  , writeComp
  , readCompAt
  , writeCompAt

    -- * Transforms
    -- | 'cmapV' applies a named operator lane-wise between two stores, pairing
    -- components by entity. It is not a bare @addps@ loop: a sparse set's dense
    -- order follows insertion history, so the two sides are matched through the
    -- sparse index. 'Dynamecs.Flat.addFlat' is the vectorised form for the case
    -- where both sides share an order.
  , cmapV
  , addStore
  , LaneOp
  , laneAdd
  , laneSub
  , laneMul
  , laneDiv
  , laneMax
  , laneMin
  , laneOther

    -- * SIMD storage
    -- | See "Dynamecs.Simd". Vectorised storage on GHC's own codegen.
    -- * Shape-generic SIMD archetype
    -- | See "Dynamecs.SimdLanes". One implementation for any lane count;
    -- measured faster than hecs at f32x2 (2.9x), f32x4 (3.1x) and f32x8
    -- (1.7x). x86-only; see the module docs.
  , ArchN
  , newArchN
  , archNLanes
  , archNCapacity
  , readPosN
  , readVelN
  , writePosN
  , writeVelN
  , fillVelN
  , joinSimdN
  , lanes2
  , lanes4
  , lanes8

    -- * SIMD archetype (entity-matched)
    -- | See "Dynamecs.SimdArch". An archetype whose join is vectorised; this is
    -- the storage that beats hecs while doing the same entity-matched work.
    -- x86-only; see the module docs.
  , Arch2
  , newArch2
  , arch2Capacity
  , readPos2
  , readVel2
  , writePos2
  , writeVel2
  , fillVel2
  , joinSimd

  , Simd2
  , newSimd2
  , simd2Size
  , readSimd2
  , writeSimd2
  , setSimd2
  , copySimd2
  , join2

    -- * Generalised over width and element type
  , SimdLane (..)
  , V4F
  , V2D
  , Proxy (..)
  , addLane
  , SimdLaneArray
  , newSimdLaneArray
  , fillSimdLane
  , joinLane
  , readLaneFloat
  , writeLaneFloat

    -- * Per-field (SoA) storage
    -- | See "Dynamecs.Soa": struct-of-arrays derived from @Generic@.
  , SoaArch
  , newSoa
  , pushSoa
  , countSoa
  , readSoa
  , joinSoa

    -- * Types re-exported for Haddock cross-references
    -- | These are the result types of functions exported above. They are listed
    -- so the documentation can link to them and so a signature in a user's own
    -- code does not have to name a module that is otherwise unused. Constructors
    -- stay unexported where the representation is an implementation detail
    -- (@Arch@ is record of unboxed vectors and IORefs).
  , Arch
  , ArchWorld
  , Mask
  , Registry
  , Plan
  , FloatArr
  ) where

import Dynamecs.Arch (Arch)
import Dynamecs.BroadPhase (Mask, Plan, Registry)
import Dynamecs.Component
import Dynamecs.Reactive (Reaction (..), ReactiveStore, baseStore, counter,
                        getReaction, newReactiveStore, noReaction, printer,
                        readReactive, setReaction, withReaction, writeReactive)
import Dynamecs.World (ArchQuery, ArchWorld, addArchetypeTo,
                     compileQuery, componentId, forArchetypes, newArchWorld,
                     querySize, runQuery)
import Dynamecs.Entity
import Dynamecs.Simd
import Dynamecs.SimdArch
import Dynamecs.SimdLanes
import Dynamecs.Soa
import Dynamecs.Focus
import Dynamecs.Store
import Dynamecs.Flat
import Dynamecs.System
