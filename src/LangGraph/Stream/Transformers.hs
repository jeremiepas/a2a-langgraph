-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The data projections: values, updates, custom, checkpoints, debug, tasks
-- and messages.
module LangGraph.Stream.Transformers
  ( ValuesTracker (..)
  , newValuesTransformer
  , valuesTransformer
  , updatesTransformer
  , customTransformer
  , checkpointsTransformer
  , debugTransformer
  , tasksTransformer
  ) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Stream.Channel (StreamChannel, channelPush, newChannel)
import LangGraph.Stream.Mux
  ( Projection (..)
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  )
import LangGraph.Stream.Types
  ( EventData (..)
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  )
import LangGraph.Types (Interrupt, StreamMode (..), Value)

-- | What the @values@ transformer recorded at the run's own scope.
data ValuesTracker = ValuesTracker
  { valuesLatest :: IO (Maybe Value)
  -- ^ The last whole-state snapshot seen, the output of the run.
  , valuesInterrupted :: IO Bool
  -- ^ Whether any @values@ event carried an interrupt.
  , valuesInterrupts :: IO [Interrupt]
  -- ^ The interrupts seen, in arrival order.
  }

-- | Build the @values@ transformer for a scope together with its tracker. It
-- captures only @values@ parts whose namespace equals the scope, pushes the
-- whole state on the @values@ projection, records the interrupt flag and
-- payloads, and keeps every event in the main log.
newValuesTransformer :: Namespace -> IO (ValuesTracker, StreamTransformer mux)
newValuesTransformer (Namespace scope) = do
  ch <- newChannel "values" :: IO (StreamChannel Value)
  latest <- newIORef Nothing
  interrupts <- newIORef ([] :: [Interrupt])
  let process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadValues state ints), True) -> do
            writeIORef latest (Just state)
            modifyIORef' interrupts (<> ints)
            channelPush ch state
          _ -> pure ()
        pure True
      tracker =
        ValuesTracker
          { valuesLatest = readIORef latest
          , valuesInterrupted = not . null <$> readIORef interrupts
          , valuesInterrupts = readIORef (interrupts :: IORef [Interrupt])
          }
  pure
    ( tracker
    , (baseTransformer "values")
        { stModes = [StreamValues]
        , stNative = True
        , stInit = pure (Map.singleton "values" (Projection ch))
        , stProcess = process
        }
    )

-- | The @values@ transformer as a factory for the multiplexer.
valuesTransformer :: TransformerFactory mux
valuesTransformer scope = snd <$> newValuesTransformer scope

-- | The @updates@ transformer for a scope. It captures only @updates@ parts
-- whose namespace equals the scope, pushes each node-name-to-update map on the
-- @updates@ projection, and keeps every event in the main log.
updatesTransformer :: TransformerFactory mux
updatesTransformer (Namespace scope) = do
  ch <- newChannel "updates" :: IO (StreamChannel (Map.Map Text Value))
  let process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadUpdates upd), True) -> channelPush ch upd
          _ -> pure ()
        pure True
  pure
    (baseTransformer "updates")
      { stModes = [StreamUpdates]
      , stNative = True
      , stInit = pure (Map.singleton "updates" (Projection ch))
      , stProcess = process
      }

-- | The @custom@ transformer for a scope. It captures only @custom@ parts whose
-- namespace equals the scope, pushes the payload unchanged whatever its JSON
-- type, and keeps every event in the main log.
customTransformer :: TransformerFactory mux
customTransformer (Namespace scope) = do
  ch <- newChannel "custom" :: IO (StreamChannel Value)
  let process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadCustom v), True) -> channelPush ch v
          _ -> pure ()
        pure True
  pure
    (baseTransformer "custom")
      { stModes = [StreamCustom]
      , stNative = True
      , stInit = pure (Map.singleton "custom" (Projection ch))
      , stProcess = process
      }

-- | Build a transformer that captures one mode at the run's own scope and
-- pushes the payload picked by @select@ on a projection of the same name.
scopedValueTransformer
  :: Text
  -> StreamMode
  -> (PartPayload -> Maybe Value)
  -> TransformerFactory mux
scopedValueTransformer name mode select (Namespace scope) = do
  ch <- newChannel name :: IO (StreamChannel Value)
  let process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart p, True) | Just v <- select p -> channelPush ch v
          _ -> pure ()
        pure True
  pure
    (baseTransformer name)
      { stModes = [mode]
      , stNative = True
      , stInit = pure (Map.singleton name (Projection ch))
      , stProcess = process
      }

-- | The @checkpoints@ transformer for a scope. It captures only @checkpoints@
-- parts whose namespace equals the scope and pushes each state-snapshot payload
-- (@config@, @metadata@, @values@, @next@, @parent_config@, @tasks@). The
-- projection always exists; it stays empty when the graph has no checkpointer,
-- because the loop then emits no @checkpoints@ part.
checkpointsTransformer :: TransformerFactory mux
checkpointsTransformer =
  scopedValueTransformer "checkpoints" StreamCheckpoints $ \p -> case p of
    PayloadCheckpoints v -> Just v
    _ -> Nothing

-- | The @debug@ transformer for a scope. It captures only @debug@ parts whose
-- namespace equals the scope and pushes each step envelope (@step@,
-- @timestamp@, a @type@ among @checkpoint@, @task@ and @task_result@, and the
-- matching @payload@).
debugTransformer :: TransformerFactory mux
debugTransformer =
  scopedValueTransformer "debug" StreamDebug $ \p -> case p of
    PayloadDebug v -> Just v
    _ -> Nothing

-- | The @tasks@ transformer for a scope. It captures only @tasks@ parts whose
-- namespace equals the scope and pushes each task start payload (@id@, @name@,
-- @input@, @triggers@) and task result payload (@id@, @name@, @error@,
-- @interrupts@, @result@).
tasksTransformer :: TransformerFactory mux
tasksTransformer =
  scopedValueTransformer "tasks" StreamTasks $ \p -> case p of
    PayloadTasks v -> Just v
    _ -> Nothing
