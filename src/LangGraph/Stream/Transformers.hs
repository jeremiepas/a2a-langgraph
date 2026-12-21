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
  , MessageStream (..)
  , messagesTransformer
  ) where

import Control.Exception (ErrorCall (..), SomeException, displayException, toException)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import LangGraph.Stream.Channel
  ( StreamChannel
  , channelClose
  , channelFail
  , channelPush
  , newChannel
  )
import LangGraph.Stream.Mux
  ( Projection (..)
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  )
import LangGraph.Stream.Types
  ( EventData (..)
  , MessageChunk (..)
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

-- | The handle of one LLM call on the @messages@ projection. It is pushed when
-- the message starts, not when it finishes.
--
-- A streamed message arrives as @message-start@, @content-block-delta@ and
-- @message-finish@ (or @error@) items, each a JSON object whose @event@ field
-- names the stage, paired with metadata holding @run_id@ and @langgraph_node@.
data MessageStream = MessageStream
  { msgId :: Maybe Text
  -- ^ The message identifier, when known.
  , msgNode :: Maybe Text
  -- ^ The name of the node that made the LLM call, when known.
  , msgChunks :: StreamChannel Aeson.Value
  -- ^ The chunks of the message, in arrival order.
  , msgTextDeltas :: StreamChannel Text
  -- ^ The text deltas of the message, in arrival order.
  , msgOutput :: IO (Maybe Text)
  -- ^ The final text, once the message finished.
  , msgError :: IO (Maybe Text)
  -- ^ The terminal error text, when the message or the run failed.
  , msgComplete :: IO Bool
  -- ^ Whether the message reached a terminal state.
  }

-- | The mutable side of a handle, kept while its message is open.
data OpenMessage = OpenMessage
  { omHandle :: MessageStream
  , omText :: IORef Text
  , omOutput :: IORef (Maybe Text)
  , omError :: IORef (Maybe Text)
  , omDone :: IORef Bool
  }

newOpenMessage :: Maybe Text -> Maybe Text -> IO OpenMessage
newOpenMessage mid node = do
  chunks <- newChannel "message-chunks"
  deltas <- newChannel "message-text"
  textRef <- newIORef T.empty
  outRef <- newIORef Nothing
  errRef <- newIORef Nothing
  doneRef <- newIORef False
  pure
    OpenMessage
      { omHandle =
          MessageStream
            { msgId = mid
            , msgNode = node
            , msgChunks = chunks
            , msgTextDeltas = deltas
            , msgOutput = readIORef outRef
            , msgError = readIORef errRef
            , msgComplete = readIORef doneRef
            }
      , omText = textRef
      , omOutput = outRef
      , omError = errRef
      , omDone = doneRef
      }

-- | End a message: set its output or error, mark it complete and end both of
-- its streams (or fail them with the error).
endMessage :: OpenMessage -> Maybe Text -> Maybe SomeException -> IO ()
endMessage om out merr = do
  case merr of
    Nothing -> writeIORef (omOutput om) out
    Just e -> writeIORef (omError om) (Just (T.strip (T.pack (displayException e))))
  writeIORef (omDone om) True
  let h = omHandle om
  case merr of
    Nothing -> channelClose (msgChunks h) >> channelClose (msgTextDeltas h)
    Just e -> channelFail (msgChunks h) e >> channelFail (msgTextDeltas h) e

jsonText :: Text -> Aeson.Value -> Maybe Text
jsonText k v = case jsonField k v of
  Just (Aeson.String t) -> Just t
  _ -> Nothing

jsonField :: Text -> Aeson.Value -> Maybe Aeson.Value
jsonField k (Aeson.Object o) = KeyMap.lookup (Key.fromText k) o
jsonField _ _ = Nothing

-- | The text of a finalized message: its @content@ when a string, or the
-- concatenated @text@ blocks of a content list.
wholeText :: Aeson.Value -> Text
wholeText msg = case jsonField "content" msg of
  Just (Aeson.String t) -> t
  Just (Aeson.Array blocks) -> T.concat [t | b <- toList blocks, Just t <- [jsonText "text" b]]
  _ -> T.empty

-- | The @messages@ transformer for a scope. It pushes one 'MessageStream' per
-- LLM call as soon as the message starts, and routes later chunks to the handle
-- of their @run_id@ so concurrent calls stay apart. A start with role @tool@
-- creates no handle, a chunk with no preceding start is ignored, and a part
-- whose namespace is not the scope is ignored. A finalized message returned by
-- a node yields a handle that is already complete. Finalizing completes the
-- handles still open; failing fails them with the error text.
messagesTransformer :: TransformerFactory mux
messagesTransformer (Namespace scope) = do
  ch <- newChannel "messages" :: IO (StreamChannel MessageStream)
  table <- newIORef (Map.empty :: Map.Map Text OpenMessage)
  seen <- newIORef (Set.empty :: Set.Set Text)
  let push om = channelPush ch (omHandle om)
      start ev meta = case (jsonText "run_id" meta, jsonText "role" ev) of
        (_, Just "tool") -> pure ()
        (Just rid, _) -> do
          let mid = jsonText "message_id" ev
          om <- newOpenMessage mid (jsonText "langgraph_node" meta)
          forM_ mid $ \i -> modifyIORef' seen (Set.insert i)
          modifyIORef' table (Map.insert rid om)
          push om
        _ -> pure ()
      withOpen meta act = case jsonText "run_id" meta of
        Nothing -> pure ()
        Just rid -> do
          m <- Map.lookup rid <$> readIORef table
          forM_ m (\om -> act rid om)
      step meta payload = case jsonText "event" payload of
        Just "message-start" -> start payload meta
        Just "content-block-delta" -> withOpen meta $ \_ om -> do
          channelPush (msgChunks (omHandle om)) payload
          case jsonField "delta" payload of
            Just d | Just "text" <- jsonText "type" d, Just t <- jsonText "text" d -> do
              modifyIORef' (omText om) (<> t)
              channelPush (msgTextDeltas (omHandle om)) t
            _ -> pure ()
        Just "message-finish" -> withOpen meta $ \rid om -> do
          modifyIORef' table (Map.delete rid)
          out <- readIORef (omText om)
          endMessage om (Just out) Nothing
        Just "error" -> withOpen meta $ \rid om -> do
          modifyIORef' table (Map.delete rid)
          let msg = fromMaybe "error" (jsonText "message" payload)
          endMessage om Nothing (Just (toException (ErrorCall (T.unpack msg))))
        _ -> pure ()
      whole meta msg
        | jsonText "role" msg == Just "tool" || jsonText "type" msg == Just "tool" = pure ()
        | otherwise = do
            let mid = jsonText "id" msg
            seenIds <- readIORef seen
            if maybe False (`Set.member` seenIds) mid
              then pure ()
              else do
                om <- newOpenMessage mid (jsonText "langgraph_node" meta)
                forM_ mid $ \i -> modifyIORef' seen (Set.insert i)
                channelPush (msgChunks (omHandle om)) msg
                endMessage om (Just (wholeText msg)) Nothing
                push om
      process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadMessages (MessageDelta v) meta), True) -> step meta v
          (EventPart (PayloadMessages (MessageWhole v) meta), True) -> whole meta v
          _ -> pure ()
        pure True
      drainOpen = atomicModifyIORef' table (\t -> (Map.empty, Map.elems t))
  pure
    (baseTransformer "messages")
      { stModes = [StreamMessages]
      , stNative = True
      , stInit = pure (Map.singleton "messages" (Projection ch))
      , stProcess = process
      , stFinalize =
          drainOpen >>= mapM_ (\om -> readIORef (omText om) >>= \t -> endMessage om (Just t) Nothing)
      , stFail = \e -> drainOpen >>= mapM_ (\om -> endMessage om Nothing (Just e))
      }
