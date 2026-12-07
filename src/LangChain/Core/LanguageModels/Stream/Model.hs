-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The buffered event stream of a chat model call.
--
-- This module ports the stream and projection machinery of
-- @libs/core/langchain_core/language_models/chat_model_stream.py@ of
-- @langchain-core@ 1.8.6. One source produces the protocol events of a call;
-- the stream appends every event to one growing log and each projection reads
-- that log through its own cursor. Reading a cursor that has caught up with
-- the log pulls the next event from the source, so an event is seen once by
-- the source and once by every cursor. A cursor that falls behind replays the
-- events it missed without touching the source.
--
-- The message start keeps the identifier the producer set, and falls back to
-- the identifier the caller gave the stream when the producer set none. The
-- raw event log keeps that resolved start, so every reader sees the same id.
module LangChain.Core.LanguageModels.Stream.Model
  ( Stream (..)
  , EventSource (..)
  , ChatModelStream (..)
  , TextProjection (..)
  , ToolCallProjection (..)
  , ModelStreamError (..)
  , ToolCallChunk (..)
  , ToolCall (..)
  , Message (..)
  , newChatModelStream
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (Exception, throwIO)
import Data.Aeson (Value)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.LanguageModels.Stream.Types
  ( ContentBlock
  , Delta (..)
  , StreamEvent (..)
  , UsageMetadata
  )

-- | A pull stream of values.
--
-- A cursor is a value with one operation: 'streamNext' returns the next value,
-- or 'Nothing' when the stream has ended. The type is local to this module
-- because the event-stream change supplies the library-wide one; the shape is
-- the same so a cursor can be consumed by either.
newtype Stream a = Stream
  { streamNext :: IO (Maybe a)
  -- ^ Read the next value, or 'Nothing' at the end of the stream.
  }

-- | The producer of the events of a call.
--
-- A source is a pull action and a close action. The pull action returns the
-- next event, or 'Nothing' when the producer has no more event. The close
-- action releases whatever the producer holds and is called at most once by
-- 'modelStreamClose'.
data EventSource = EventSource
  { eventSourceNext :: IO (Maybe StreamEvent)
  -- ^ Pull the next event, or 'Nothing' at the end of the source.
  , eventSourceClose :: IO ()
  -- ^ Release the source. Called once, by 'modelStreamClose'.
  }

-- | One call in progress, as a shared event log and its projections.
--
-- Every field is a reader of the same log. 'newEventCursor' makes a fresh raw
-- cursor, 'modelStreamText' and 'modelStreamReasoning' read the deltas of their
-- kind, 'modelStreamToolCalls' reads the tool call argument slices, and
-- 'modelStreamOutput' drains the log and returns the assembled message. The
-- event log is not compacted.
data ChatModelStream = ChatModelStream
  { newEventCursor :: IO (Stream StreamEvent)
  -- ^ Make a fresh raw cursor over the shared event log.
  , modelStreamText :: !TextProjection
  -- ^ The text projection of the call.
  , modelStreamReasoning :: !TextProjection
  -- ^ The reasoning projection of the call.
  , modelStreamToolCalls :: !ToolCallProjection
  -- ^ The tool call projection of the call.
  , modelStreamOutput :: IO Message
  -- ^ Drain the log and return the assembled message.
  , modelStreamGatewayMetadata :: IO (Maybe Value)
  -- ^ The gateway metadata the bridge kept out of the events.
  , modelStreamClose :: IO ()
  -- ^ Close the stream. The close is idempotent.
  , modelStreamFinished :: IO Bool
  -- ^ Whether the message finish has arrived.
  }

-- | A projection of the text (or reasoning) deltas of a call.
--
-- 'textProjectionNext' yields the deltas of its kind as they arrive, one at a
-- time. 'textProjectionFinal' drains the stream and returns the final text.
data TextProjection = TextProjection
  { textProjectionNext :: IO (Maybe Text)
  -- ^ Yield the next delta of the projection.
  , textProjectionFinal :: IO Text
  -- ^ Drain the stream and return the final text.
  }

-- | A projection of the tool call argument slices of a call.
--
-- 'toolCallProjectionNext' yields one chunk per new argument slice.
-- 'toolCallProjectionFinal' drains the stream and returns the assembled calls.
data ToolCallProjection = ToolCallProjection
  { toolCallProjectionNext :: IO (Maybe ToolCallChunk)
  -- ^ Yield the next tool call argument slice.
  , toolCallProjectionFinal :: IO [ToolCall]
  -- ^ Drain the stream and return the assembled tool calls.
  }

-- | A failure of a chat model stream.
data ModelStreamError
  = -- | The stream was closed before it produced its message.
    ModelStreamClosed
  | -- | The stream ended without a message finish.
    ModelStreamFinishedWithoutMessage
  deriving stock (Eq)

-- | Show the Python message of a stream failure.
instance Show ModelStreamError where
  show ModelStreamClosed = "stream closed"
  show ModelStreamFinishedWithoutMessage =
    "Stream finished without producing a message"

-- | A stream failure can abort a read.
instance Exception ModelStreamError

-- | One tool call argument slice, with the call identity seen so far.
data ToolCallChunk = ToolCallChunk
  { toolCallChunkId :: !(Maybe Text)
  -- ^ The identifier of the call, when one was seen.
  , toolCallChunkName :: !(Maybe Text)
  -- ^ The name of the call, when one was seen.
  , toolCallChunkArgs :: !(Maybe Text)
  -- ^ The new slice of arguments.
  , toolCallChunkIndex :: !(Maybe Int)
  -- ^ The provider index of the call, when one was seen.
  }
  deriving stock (Eq, Show)

-- | One assembled tool call.
data ToolCall = ToolCall
  { toolCallId :: !Text
  -- ^ The identifier of the call.
  , toolCallName :: !Text
  -- ^ The name of the call.
  , toolCallArgs :: !Value
  -- ^ The parsed arguments of the call.
  }
  deriving stock (Eq, Show)

-- | The message assembled from the events of a call.
data Message = Message
  { messageId :: !(Maybe Text)
  -- ^ The identifier of the message.
  , messageContent :: ![ContentBlock]
  -- ^ The finished content blocks of the message.
  , messageText :: !Text
  -- ^ The text accumulated from the text deltas.
  , messageResponseMetadata :: !(Map Text Value)
  -- ^ The metadata of the message start and finish.
  , messageUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The token usage reported on the message finish.
  }
  deriving stock (Eq, Show)

-- | The shared, growing state of one call.
data StreamState = StreamState
  { streamEvents :: !(Seq StreamEvent)
  -- ^ Every event pulled from the source so far.
  , streamSourceDone :: !Bool
  -- ^ Whether the source returned 'Nothing'.
  , streamMessageDone :: !Bool
  -- ^ Whether the message finish has been appended.
  , streamClosed :: !Bool
  -- ^ Whether the stream has been closed.
  , streamSourceClosed :: !Bool
  -- ^ Whether the source close action has run.
  }

-- | The empty state of a call.
initialState :: StreamState
initialState =
  StreamState
    { streamEvents = Seq.empty
    , streamSourceDone = False
    , streamMessageDone = False
    , streamClosed = False
    , streamSourceClosed = False
    }

-- | Create a call stream from a source and a fallback message identifier.
--
-- The identifier is used for a message start whose producer set none; a start
-- that carries its own identifier keeps it. The source is pulled lazily, by
-- whichever cursor needs the next event.
newChatModelStream :: Maybe Text -> EventSource -> IO ChatModelStream
newChatModelStream constructorId source = do
  stateVar <- newMVar initialState
  textProjection <- newTextProjection stateVar source constructorId textDelta
  reasoningProjection <-
    newTextProjection stateVar source constructorId reasoningDelta
  toolCallProjection <- newToolCallProjection stateVar source constructorId
  let cursor = do
        offsetRef <- newIORef 0
        pure
          Stream
            { streamNext = nextEvent stateVar source constructorId offsetRef
            }
      output = do
        events <- drainEventLog stateVar source constructorId
        state <- readMVar stateVar
        if streamClosed state && not (streamMessageDone state)
          then throwIO ModelStreamClosed
          else
            if not (any isMessageFinish events)
              then throwIO ModelStreamFinishedWithoutMessage
              else pure (assembleMessage constructorId events)
      close = closeStream stateVar source
      finished = streamMessageDone <$> readMVar stateVar
  pure
    ChatModelStream
      { newEventCursor = cursor
      , modelStreamText = textProjection
      , modelStreamReasoning = reasoningProjection
      , modelStreamToolCalls = toolCallProjection
      , modelStreamOutput = output
      , modelStreamGatewayMetadata = pure Nothing
      , modelStreamClose = close
      , modelStreamFinished = finished
      }

-- | The selector of a text delta.
textDelta :: Delta -> Maybe Text
textDelta (TextDelta text) = Just text
textDelta _ = Nothing

-- | The selector of a reasoning delta.
reasoningDelta :: Delta -> Maybe Text
reasoningDelta (ReasoningDelta reasoning) = Just reasoning
reasoningDelta _ = Nothing

-- | Build a text projection over the shared log.
newTextProjection ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  (Delta -> Maybe Text) ->
  IO TextProjection
newTextProjection stateVar source constructorId select = do
  offsetRef <- newIORef 0
  let next = do
        offset <- readIORef offsetRef
        event <- readEventAt stateVar source constructorId offset
        case event of
          Nothing -> pure Nothing
          Just appended -> do
            writeIORef offsetRef (offset + 1)
            case appended of
              ContentBlockDelta _ delta -> case select delta of
                Just text -> pure (Just text)
                Nothing -> next
              _ -> next
      final = do
        events <- drainEventLog stateVar source constructorId
        pure
          ( Text.concat
              [ text
              | ContentBlockDelta _ delta <- events
              , Just text <- [select delta]
              ]
          )
  pure TextProjection
    { textProjectionNext = next
    , textProjectionFinal = final
    }

-- | Build a tool call projection over the shared log.
newToolCallProjection ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  IO ToolCallProjection
newToolCallProjection stateVar source constructorId = do
  offsetRef <- newIORef 0
  let next = do
        offset <- readIORef offsetRef
        event <- readEventAt stateVar source constructorId offset
        case event of
          Nothing -> pure Nothing
          Just appended -> do
            writeIORef offsetRef (offset + 1)
            case appended of
              ContentBlockDelta _ (ToolCallArgsDelta arguments) ->
                pure
                  ( Just
                      ToolCallChunk
                        { toolCallChunkId = Nothing
                        , toolCallChunkName = Nothing
                        , toolCallChunkArgs = Just arguments
                        , toolCallChunkIndex = Nothing
                        }
                  )
              _ -> next
  pure ToolCallProjection
    { toolCallProjectionNext = next
    , toolCallProjectionFinal = pure []
    }

-- | Read the event at an offset, pulling the source when the log is behind.
readEventAt ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  Int ->
  IO (Maybe StreamEvent)
readEventAt stateVar source constructorId offset =
  modifyMVar stateVar $ \state ->
    if offset < Seq.length (streamEvents state)
      then pure (state, Just (Seq.index (streamEvents state) offset))
      else
        if streamSourceDone state
          || streamMessageDone state
          || streamClosed state
          then pure (state, Nothing)
          else do
            next <- eventSourceNext source
            case next of
              Nothing -> pure (state {streamSourceDone = True}, Nothing)
              Just event -> do
                let resolved = resolveStartId constructorId event
                    appended =
                      state
                        { streamEvents = streamEvents state |> resolved
                        , streamMessageDone = isMessageFinish resolved
                        }
                pure (appended, Just resolved)

-- | Make the message start identifier the producer's, or the constructor's.
resolveStartId :: Maybe Text -> StreamEvent -> StreamEvent
resolveStartId constructorId event = case event of
  MessageStart Nothing role metadata ->
    MessageStart constructorId role metadata
  _ -> event

-- | Whether an event is the one message finish of the call.
isMessageFinish :: StreamEvent -> Bool
isMessageFinish MessageFinish {} = True
isMessageFinish _ = False

-- | Read every event from the beginning to the end of the log.
drainEventLog ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  IO [StreamEvent]
drainEventLog stateVar source constructorId = go 0 []
  where
    go offset completed = do
      event <- readEventAt stateVar source constructorId offset
      case event of
        Nothing -> pure (reverse completed)
        Just appended -> go (offset + 1) (appended : completed)

-- | The raw cursor step: read one event at an offset and advance the offset.
nextEvent ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  IORef Int ->
  IO (Maybe StreamEvent)
nextEvent stateVar source constructorId offsetRef = do
  offset <- readIORef offsetRef
  event <- readEventAt stateVar source constructorId offset
  case event of
    Nothing -> pure Nothing
    Just appended -> do
      writeIORef offsetRef (offset + 1)
      pure (Just appended)

-- | Close the stream, calling the source close action once.
closeStream :: MVar StreamState -> EventSource -> IO ()
closeStream stateVar source =
  modifyMVar_ stateVar $ \state ->
    if streamSourceClosed state
      then pure state
      else do
        eventSourceClose source
        pure
          state
            { streamClosed = True
            , streamSourceClosed = True
            }

-- | Build the message from the events of a finished call.
assembleMessage :: Maybe Text -> [StreamEvent] -> Message
assembleMessage constructorId events =
  Message
    { messageId = messageStartIdOf events <|> constructorId
    , messageContent =
        [ block
        | ContentBlockFinish _ block <- events
        ]
    , messageText =
        Text.concat
          [ text
          | ContentBlockDelta _ (TextDelta text) <- events
          ]
    , messageResponseMetadata =
        Map.unions
          [ messageStartMetadataOf events
          , messageFinishMetadataOf events
          ]
    , messageUsageMetadata = messageFinishUsageOf events
    }

-- | The identifier of the first message start.
messageStartIdOf :: [StreamEvent] -> Maybe Text
messageStartIdOf events = case [identifier | MessageStart identifier _ _ <- events] of
  (identifier : _) -> identifier
  [] -> Nothing

-- | The metadata of the first message start.
messageStartMetadataOf :: [StreamEvent] -> Map Text Value
messageStartMetadataOf events =
  case [metadata | MessageStart _ _ metadata <- events] of
    (metadata : _) -> metadata
    [] -> Map.empty

-- | The metadata of the first message finish.
messageFinishMetadataOf :: [StreamEvent] -> Map Text Value
messageFinishMetadataOf events =
  case [metadata | MessageFinish metadata _ _ _ <- events] of
    (metadata : _) -> metadata
    [] -> Map.empty

-- | The usage of the first message finish.
messageFinishUsageOf :: [StreamEvent] -> Maybe UsageMetadata
messageFinishUsageOf events =
  case [usage | MessageFinish _ usage _ _ <- events] of
    (usage : _) -> usage
    [] -> Nothing
