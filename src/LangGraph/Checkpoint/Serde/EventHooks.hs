-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The listener registry that observes serializer allowlist decisions and the
-- IO-facing serializer that emits them.
--
-- A listener is a callback that receives one @SerdeEvent@ for each decision a
-- read makes. Registration returns the action that removes the listener
-- again, so a caller can observe a region and stop observing it afterwards.
-- 'loadsTypedIO' runs the pure decoder and passes each event it returns to the
-- serializer's 'serdeEmit' action. A tag in the built-in safe set or in the
-- allowlist makes no decision that needs reporting, so it emits no event; a
-- blocked tag or a refused method emits exactly one event. The registry is
-- process-global and safe to use from several threads.
module LangGraph.Checkpoint.Serde.EventHooks
  ( SerdeEventKind (..)
  , SerdeEvent (..)
  , Serde (..)
  , registerSerdeEventListener
  , emitSerdeEvent
  , loadsTypedIO
  , serdeEventListenerCount
  , typeBlockedEvent
  , typeUnregisteredEvent
  , methodBlockedEvent
  , serdeMethodAllowed
  , refuseSerdeMethod
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Exception
  ( AsyncException
  , SomeException (..)
  , catch
  , displayException
  , fromException
  , throwIO
  )
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError
  , SerdeEvent (..)
  , SerdeEventKind (..)
  , SerdeType
  , TypedValue
  , loadsTypedWithEvents
  , methodBlockedEvent
  , typeBlockedEvent
  , typeUnregisteredEvent
  )
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | The IO-facing serializer: a configuration and the action that emits the
-- events a read returns.
data Serde = Serde
  { -- | The type tags a read may decode.
    serdeConfig :: !SerdeConfig
  , -- | How a read emits its allowlist events.
    serdeEmit :: SerdeEvent -> IO ()
  }

-- | Decode a value and emit the allowlist events of the pure decoder.
--
-- The result is the one the pure decoder returns; each event that
-- 'loadsTypedWithEvents' returns is passed to 'serdeEmit' in order.
loadsTypedIO
  :: forall a. SerdeType a
  => Serde
  -> TypedValue
  -> IO (Either SerdeError a)
loadsTypedIO serde typed = do
  let (result, events) = loadsTypedWithEvents (serdeConfig serde) typed
  mapM_ (serdeEmit serde) events
  pure result

-- | The method invocations a read may make.
--
-- The safe set follows @SAFE_MSGPACK_METHODS@ of @_msgpack.py@: only
-- @datetime.datetime.fromisoformat@ is permitted. A method outside this set is
-- refused, and the read emits a 'MethodBlocked' event.
safeSerdeMethods :: Set (Text, Text, Text)
safeSerdeMethods =
  Set.singleton ("datetime", "datetime", "fromisoformat")

-- | Whether a method named by a serialized value may be invoked.
--
-- The arguments are the type's module, the type's name and the method name.
serdeMethodAllowed :: Text -> Text -> Text -> Bool
serdeMethodAllowed moduleName name method =
  Set.member (moduleName, name, method) safeSerdeMethods

-- | Refuse a method invocation and emit its blocked-method event.
--
-- The result is 'True' when the method is in the safe set and 'False' when it
-- is refused. A refused method emits exactly one 'MethodBlocked' event through
-- the serializer; an allowed method emits none.
refuseSerdeMethod :: Serde -> Text -> Text -> Text -> IO Bool
refuseSerdeMethod serde moduleName name method
  | serdeMethodAllowed moduleName name method = pure True
  | otherwise = do
      serdeEmit serde (methodBlockedEvent moduleName name method)
      pure False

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
--
-- A listener that throws does not stop the event: its exception is written to
-- @stderr@ and the remaining listeners still receive the event. An
-- asynchronous exception is rethrown so cancellation is not swallowed.
emitSerdeEvent :: SerdeEvent -> IO ()
emitSerdeEvent event = do
  callbacks <-
    withMVar serdeEventListeners (pure . fmap listenerCallback)
  mapM_ (runListener event) callbacks

-- | Run one listener, reporting a synchronous failure to @stderr@ without
-- letting it escape.
runListener :: SerdeEvent -> (SerdeEvent -> IO ()) -> IO ()
runListener event callback =
  catch
    (callback event)
    ( \someException@(SomeException exception) ->
        case fromException someException :: Maybe AsyncException of
          Just async -> throwIO async
          Nothing ->
            hPutStrLn stderr $
              "serde event listener failed: " <> displayException exception
    )

-- | The number of listeners currently registered.
--
-- This is the count the registry test helper observes before and after
-- registering and unregistering a listener.
serdeEventListenerCount :: IO Int
serdeEventListenerCount =
  withMVar serdeEventListeners (pure . length)
