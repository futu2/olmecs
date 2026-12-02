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
-- There is no Template Haskell and no @Component@ class. A world is a record of
-- stores; a component is any unboxed type the world has a store for, and the
-- store is found by type at compile time.
--
-- > data World = World (SparseSet Position) (SparseSet Velocity)
-- >   deriving (Generic)
-- >
-- > step :: System World ()
-- > step = eachInPlace @Velocity $ \v -> ...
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
  , HasStore (..)
  , focusStore
  , Components
  , GetStore

    -- * Systems
    -- | A system is @ReaderT world IO@. The world handle is read-only; the
    -- arrays behind the stores are not.
  , System
  , Component
  , runSystem
  , each
  , eachWith
  , eachInPlace
  , eachJoin
  , forMember
  , forEachWithStore
  , collectWhere
  , count
  , askWorld
  , withStore
  , spawnWith
  , spawnWith2
  , spawn
  , spawn2
  , spawn3
  , spawn4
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
    -- Its @World@ type is deliberately /not/ re-exported here: @data World@ is
    -- the natural name for a user's own world record, and exporting a type with
    -- the same name would make every such program ambiguous. Import
    -- "Dynamecs.World" for it, or use these functions unqualified.
  , newArchWorld
  , componentId
  , ArchQuery
  , compileQuery
  , runQuery
  , querySize
  , forArchetypes
  , addArchetypeTo

    -- * Unified component stores
    -- | See "Dynamecs.Component". One @Store c@ for every component; the storage
    -- and its width are chosen from the component's 'Generic' shape, so the user
    -- never names @SparseSet@, @Arch@, @ArchN@ or @Simd2@.
    --
    -- A 2-, 4- or 8-float component gets a packed float array of that width;
    -- anything else gets a sparse set. 'LanesOf' is the type-level width, the
    -- same one 'newStore' passes to the allocator.
    --
    -- The selection is a compile-time fact: a join through 'Store' compiles to
    -- the same @addps@ loop as calling "Dynamecs.SimdLanes.addFloatArr" by hand.
  , Store (..)
  , newStore
  , newSparseStore
  , storeCapacity
  , storeLanes
  , readStore
  , writeStore
  , fillStore
  , StorageOf
  , LanesOf
  , IsPairFloat
  , SparseArr (..)

    -- * Transforms
    -- | The default is 'cmap': any component function, correctly but scalar.
    -- Reach for 'cmapV' when the operation is one of add/sub/mul/div, which is
    -- 6x faster.
    --
    -- 'cmap' carries a component value through two scalar lanes, so it applies
    -- to two-float components only. 'cmapV' works at every packed width.
  , cmap
  , cmapV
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
