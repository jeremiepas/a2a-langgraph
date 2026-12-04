-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The listener registry that observes serializer allowlist decisions.
--
-- A listener is a callback that receives one 'SerdeEvent' for each decision a
-- read makes. Registration returns the action that removes the listener
-- again, so a caller can observe a region and stop observing it afterwards.
-- The registry is process-global and safe to use from several threads.
module LangGraph.Checkpoint.Serde.EventHooks
  ( SerdeEventKind (..)
  , SerdeEvent (..)
  , registerSerdeEventListener
  , emitSerdeEvent
  , serdeEventListenerCount
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Data.Text (Text)
import System.IO.Unsafe (unsafePerformIO)

-- | The kind of an allowlist decision recorded by a read.
data SerdeEventKind
  = -- | The value's tag is outside the serializer's allowlist.
    TypeBlocked
  | -- | The value's tag is declared by a type but outside the graph allowlist.
    TypeUnregistered
  | -- | A method named by the value is refused by the serializer.
    MethodBlocked
  deriving stock (Eq, Show)

-- | One allowlist decision, as observed by a listener.
data SerdeEvent = SerdeEvent
  { -- | The kind of the decision.
    serdeEventKind :: !SerdeEventKind
  , -- | The module part of the tag, empty when the tag has no dot.
    serdeEventModule :: !Text
  , -- | The name part of the tag.
    serdeEventName :: !Text
  , -- | The method name, for a method decision.
    serdeEventMethod :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | A registered listener, with the identifier that unregisters it.
data Listener = Listener
  { -- | The identifier returned to the caller as an unregister action.
    listenerId :: !Int
  , -- | The callback that receives an event.
    listenerCallback :: SerdeEvent -> IO ()
  }

-- | The process-global list of registered listeners, in registration order.
serdeEventListeners :: MVar [Listener]
serdeEventListeners = unsafePerformIO (newMVar [])
{-# NOINLINE serdeEventListeners #-}

-- | The identifier to give the next registered listener.
nextListenerId :: MVar Int
nextListenerId = unsafePerformIO (newMVar 0)
{-# NOINLINE nextListenerId #-}

-- | Register a listener and return the action that unregisters it.
--
-- Listeners receive events in registration order. Unregistering a listener
-- that is already gone does nothing.
registerSerdeEventListener :: (SerdeEvent -> IO ()) -> IO (IO ())
registerSerdeEventListener callback = do
  identifier <- modifyMVar nextListenerId $ \next ->
    let current = next + 1
     in pure (current, next)
  modifyMVar_ serdeEventListeners $ \listeners ->
    pure (listeners <> [Listener identifier callback])
  pure $ modifyMVar_ serdeEventListeners $ \listeners ->
    pure (filter ((/= identifier) . listenerId) listeners)

-- | Send one event to every listener currently registered.
emitSerdeEvent :: SerdeEvent -> IO ()
emitSerdeEvent event = do
  callbacks <-
    withMVar serdeEventListeners (pure . fmap listenerCallback)
  mapM_ ($ event) callbacks

-- | The number of listeners currently registered.
--
-- This is the count the registry test helper observes before and after
-- registering and unregistering a listener.
serdeEventListenerCount :: IO Int
serdeEventListenerCount =
  withMVar serdeEventListeners (pure . length)
