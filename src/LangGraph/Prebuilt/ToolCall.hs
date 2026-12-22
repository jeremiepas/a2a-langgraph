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
-- | The tool-call stream handle and transformer of the prebuilt agent.
module LangGraph.Prebuilt.ToolCall
    ( ToolCallStream (..)
    , OpenToolCall (..)
    , toolCallTransformer
    ) where

import Control.Exception (ErrorCall (..), SomeException, displayException, toException)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text, pack, strip, unpack)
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
    , Namespace (..)
    , PartPayload (..)
    , ProtocolEvent (..)
    )
import LangGraph.Types (StreamMode (..), Value)

-- | The handle of one tool call on the @tool_calls@ projection. It is pushed
-- when the tool call starts, not when it finishes.
--
-- A streamed tool call arrives as @tool-start@, @tool-output-delta@ and
-- @tool-finish@ (or @tool-error@) events, each a payload of the @tools@ mode
-- carrying the tool-call identifier. A finalized tool call returned by the graph
-- yields a handle that is already complete, its output unwrapped from any tool
-- message.
data ToolCallStream = ToolCallStream
    { tcId :: Text
    -- ^ The tool-call identifier.
    , tcName :: Text
    -- ^ The name of the tool.
    , tcInput :: Maybe Value
    -- ^ The input of the call, when known.
    , tcDeltas :: StreamChannel Value
    -- ^ The chunks of output, in arrival order.
    , tcOutput :: IO (Maybe Value)
    -- ^ The final output, once the tool call finished.
    , tcError :: IO (Maybe Text)
    -- ^ The terminal error text, when the tool call or the run failed.
    , tcComplete :: IO Bool
    -- ^ Whether the tool call reached a terminal state.
    }

-- | The mutable side of a handle, kept while its tool call is open.
data OpenToolCall = OpenToolCall
    { otHandle :: ToolCallStream
    , otInput :: IORef Value
    , otOutput :: IORef (Maybe Value)
    , otError :: IORef (Maybe Text)
    , otDone :: IORef Bool
    }

newOpenToolCall :: Text -> Text -> Maybe Value -> IO OpenToolCall
newOpenToolCall toolCallId name input = do
  deltas <- newChannel "tool-deltas"
  inputRef <- newIORef (fromMaybe Aeson.Null input)
  outRef <- newIORef Nothing
  errRef <- newIORef Nothing
  doneRef <- newIORef False
  pure
    OpenToolCall
      { otHandle =
          ToolCallStream
            { tcId = toolCallId
            , tcName = name
            , tcInput = input
            , tcDeltas = deltas
            , tcOutput = readIORef outRef
            , tcError = readIORef errRef
            , tcComplete = readIORef doneRef
            }
      , otInput = inputRef
      , otOutput = outRef
      , otError = errRef
      , otDone = doneRef
      }

-- | End a tool call: set its output or error, mark it complete and end its
-- delta stream (or fail it with the error). Passing 'Nothing' as output leaves
-- whatever the ref already holds.
endToolCall :: OpenToolCall -> Maybe Value -> Maybe SomeException -> IO ()
endToolCall ot out merr = do
  case merr of
    Nothing -> maybe (pure ()) (writeIORef (otOutput ot)) (Just out)
    Just e -> writeIORef (otError ot) (Just (strip (pack (displayException e))))
  writeIORef (otDone ot) True
  let h = otHandle ot
  case merr of
    Nothing -> channelClose (tcDeltas h)
    Just e -> channelFail (tcDeltas h) e

-- | The @tool_calls@ transformer for a scope. It pushes one 'ToolCallStream' per
-- tool call as soon as it starts, and routes later deltas to the handle of their
-- tool-call identifier so concurrent calls stay apart. A delta with no preceding
-- start is ignored, and a payload whose namespace is not the scope is ignored. A
-- finalized tool call returned by a node yields a handle that is already complete.
-- Finalizing completes the handles still open; failing fails them with the error.
-- It passes the @tools@ events to the main log.
toolCallTransformer :: TransformerFactory mux
toolCallTransformer (Namespace scope) = do
  ch <- newChannel "tool_calls" :: IO (StreamChannel ToolCallStream)
  table <- newIORef (Map.empty :: Map.Map Text OpenToolCall)
  let push ot = channelPush ch (otHandle ot)
      start ev = case ev of
        Aeson.Object o ->
          let value = Aeson.toJSON (KeyMap.toMap o)
          in case (jsonText "tool_call_id" value, jsonText "name" value, maybeArgText ev) of
                (Just id0, Just name0, input0) -> doStart id0 name0 input0
                _ -> pure ()
        _ -> pure ()
      withOpen meta act = case jsonText "tool_call_id" meta of
        Nothing -> pure ()
        Just tid -> do
          om <- Map.lookup tid <$> readIORef table
          forM_ om (act tid)
      step payload = case jsonText "event" payload of
        Just "tool-start" -> start payload
        Just "tool-output-delta" -> withOpen payload $ \_ om -> channelPush (tcDeltas (otHandle om)) payload
        Just "tool-finish" -> withOpen payload $ \_ om -> do
          modifyIORef' table (Map.delete (otId om))
          let content = fromMaybe Aeson.Null (jsonValueMaybe "content" (jsonField "message" payload))
          writeIORef (otOutput om) (Just (Aeson.object [("content", content)]))
          writeIORef (otDone om) True
          channelClose (tcDeltas (otHandle om))
        Just "tool-error" -> withOpen payload $ \_ om -> do
          modifyIORef' table (Map.delete (otId om))
          let msg = fromMaybe "error" (jsonText "message" payload)
          endToolCall om Nothing (Just (toException (ErrorCall (unpack msg))))
        _ -> case jsonField "content" payload of
          Just content -> doStartFromMessage payload content
          Nothing -> pure ()
      otId = tcId . otHandle
      process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadTools v), True) -> step v
          (EventPart (PayloadTasks v), True) -> startFromTask v
          _ -> pure ()
        pure True
      startFromTask v =
        case v of
          Aeson.Object o ->
            let value = Aeson.toJSON (KeyMap.toMap o)
            in case (jsonText "name" value, jsonText "tool_call_id" value, maybeArgText v) of
                  (Just name0, Just id0, input0) -> doStart id0 name0 input0
                  _ -> pure ()
          _ -> pure ()
      doStart id0 name0 input = do
        om <- newOpenToolCall id0 name0 input
        modifyIORef' table (Map.insert id0 om)
        push om
      doStartFromMessage payload content = do
        case (jsonText "tool_call_id" payload, jsonText "name" payload) of
          (Just tid, Just name) -> do
            om <- newOpenToolCall tid name (jsonField "args" payload)
            writeIORef (otOutput om) (Just (Aeson.object [("content", content)]))
            writeIORef (otDone om) True
            channelClose (tcDeltas (otHandle om))
            push om
          _ -> pure ()
      maybeArgText :: Value -> Maybe Value
      maybeArgText v = jsonField "args" v
      drainOpen = atomicModifyIORef' table (\t -> (Map.empty, Map.elems t))
  pure
    (baseTransformer "tool_calls")
      { stModes = [StreamTools]
      , stNative = True
      , stInit = pure (Map.singleton "tool_calls" (Projection ch))
      , stProcess = process
      , stFinalize =
          drainOpen >>= mapM_ (\om -> endToolCall om Nothing Nothing)
      , stFail = \e -> drainOpen >>= mapM_ (\om -> endToolCall om Nothing (Just e))
      }

jsonText :: Text -> Aeson.Value -> Maybe Text
jsonText k v = case jsonField k v of
  Just (Aeson.String t) -> Just t
  _ -> Nothing

-- | Like 'jsonField', but the value may already be a 'Maybe' object (for
-- example the @message@ field of a @tool-finish@ payload), so it is unwrapped
-- to its 'content' field.
jsonValueMaybe :: Text -> Maybe Aeson.Value -> Maybe Aeson.Value
jsonValueMaybe k (Just (Aeson.Object o)) = KeyMap.lookup (Key.fromText k) o
jsonValueMaybe _ _ = Nothing

jsonField :: Text -> Aeson.Value -> Maybe Aeson.Value
jsonField k (Aeson.Object o) = KeyMap.lookup (Key.fromText k) o
jsonField _ _ = Nothing
