{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Reactions to component writes: run a callback whenever a component changes.
--
-- == Why this is a wrapper, not a hook
--
-- A reaction has to observe every write, so it has to sit between the caller and
-- the storage. The tempting place is a hook inside 'Dynamecs.Component.Store',
-- but that puts a branch in the hottest path in the library so that most worlds
-- can pay for a feature they never use.
--
-- So it is a wrapper:
--
-- > plan  :: Store Position            -- writes cost exactly what they did
-- > rplan :: ReactiveStore Position    -- writes read an IORef and call back
--
-- A world that wants reactions wraps the stores it cares about. One that does
-- not, does not, and its write path is unchanged. This is the shape apecs uses
-- (@Reactive r s@ wraps store @s@) for the same reason.
--
-- The two views share storage, so a write through either is visible through the
-- other; only the reactive view fires the callback.
--
-- == What a reaction sees
--
-- 'Reaction' takes the entity index, the previous pair of lanes, and the new pair.
-- That covers the uses apecs documents:
--
-- | use | how |
-- |---|---|
-- | log every change (`Printer`) | ignore the values, log the index |
-- | count entities (`ComponentCounter`) | increment when the old value was absent |
-- | maintain a secondary index (`EnumMap`) | update the key -> entity map |
--
-- The values are 'Float' lanes rather than components, because that is what the
-- storage holds. A reaction that needs the component rebuilds it with
-- 'Dynamecs.Component.fromLanes'.
module Dynamecs.Reactive
  ( -- * Reactions
    Reaction (..)
  , noReaction

    -- * Reactive stores
  , ReactiveStore

    -- * Construction
  , newReactiveStore
  , baseStore

    -- * Single-entity access
  , readReactive
  , writeReactive

    -- * Controlling the reaction
  , setReaction
  , getReaction
  , withReaction

    -- * Ready-made reactions
  , printer
  , counter
  ) where

import Control.Exception (mask)
import Data.IORef

import Dynamecs.Flat (FlatComp, FloatOnly)

import Dynamecs.Component (Store, readStore, writeStore)

-- | What to run when a component changes: entity index, the lanes before, and
-- the lanes after.
--
-- A record rather than a type class, so a store can be given a different
-- reaction at runtime with 'setReaction'.
newtype Reaction = Reaction
  { runReaction :: Int -> (Float, Float) -> (Float, Float) -> IO ()
  }

-- | A reaction that does nothing.
noReaction :: Reaction
noReaction = Reaction (\_ _ _ -> pure ())

-- | A store whose writes trigger a reaction.
--
-- @c@ is phantom, like the parameter on 'Dynamecs.Component.Store': two reactive
-- stores of different components must not share a type.
data ReactiveStore c = ReactiveStore
  !(Store c)
  !(IORef Reaction)

-- | Wrap a store so its writes trigger a reaction.
newReactiveStore :: Store c -> Reaction -> IO (ReactiveStore c)
newReactiveStore s r = ReactiveStore s <$> newIORef r

-- | The underlying store. Reads and bulk transforms through this do /not/ fire
-- the reaction.
baseStore :: ReactiveStore c -> Store c
baseStore (ReactiveStore s _) = s

-- | Read one lane. Reads never fire the reaction.
readReactive
  :: forall c. (FlatComp c, FloatOnly c)
  => ReactiveStore c -> Int -> Int -> IO Float
readReactive (ReactiveStore s _) = readStore s

-- | Write one lane, then run the reaction with the previous and new values.
--
-- The previous value is read before the write, which is one extra load per
-- write. That is the cost of the wrapper and the reason it is opt-in.
writeReactive
  :: forall c. (FlatComp c, FloatOnly c)
  => ReactiveStore c -> Int -> Int -> Float -> IO ()
writeReactive (ReactiveStore s rref) i l x = do
  oldL <- readStore s i 0
  oldR <- readStore s i 1
  writeStore s i l x
  newL <- readStore s i 0
  newR <- readStore s i 1
  r <- readIORef rref
  runReaction r i (oldL, oldR) (newL, newR)

-- | Replace the reaction. Takes effect on the next write.
setReaction :: ReactiveStore c -> Reaction -> IO ()
setReaction (ReactiveStore _ rref) = writeIORef rref

-- | The current reaction.
getReaction :: ReactiveStore c -> IO Reaction
getReaction (ReactiveStore _ rref) = readIORef rref

-- | Run an action with a temporary reaction, restoring the previous one after.
--
-- Restores even if the action throws, because the restore is in a masked
-- bracket — a failed reaction should not leave the store with a temporary
-- reaction installed.
withReaction :: ReactiveStore c -> Reaction -> IO a -> IO a
withReaction (ReactiveStore _ rref) r act =
  mask $ \restore -> do
    old <- readIORef rref
    writeIORef rref r
    out <- restore act
    writeIORef rref old
    pure out

-- | A reaction that logs every change, like apecs' @Printer@.
printer :: (Int -> String -> IO ()) -> Reaction
printer out = Reaction $ \e old new ->
  out e ("entity " ++ show e ++ ": " ++ show old ++ " -> " ++ show new)

-- | A reaction that counts writes, like apecs' @ComponentCounter@.
--
-- Returns the reaction and the 'IORef' holding the count.
counter :: IO (Reaction, IORef Int)
counter = do
  ref <- newIORef 0
  let r = Reaction $ \_ _ _ -> modifyIORef' ref (+ 1)
  pure (r, ref)
