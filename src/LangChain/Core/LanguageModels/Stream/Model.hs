-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The buffered event stream of a chat model call.
--
-- Ported from @libs/core/langchain_core/language_models/chat_model_stream.py@
-- of @langchain-core@ 1.8.6. This module provides the stream and projection
-- machinery. One source produces the protocol events of a call;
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
  , InvalidToolCall (..)
  , MessageContent (..)
  , Message (..)
  , BlockSlot (..)
  , accumulateBlocks
  , newChatModelStream
  , closeModelStream
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (Exception, throwIO)
import Data.Aeson (Value (..), decodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..), fromJSON)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex
  , ContentBlock (..)
  , Delta (..)
  , NonStandardContentBlock (..)
  , StreamEvent (..)
  , TextContentBlock (..)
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
--
-- The shape is the minimal protocol tool call: the identifier, the name, the
-- parsed arguments and the @tool_call@ discriminator. A server tool call and
-- a tool call chunk stay on the content blocks and are not projected here.
data ToolCall = ToolCall
  { toolCallId :: !Text
  -- ^ The identifier of the call.
  , toolCallName :: !Text
  -- ^ The name of the call.
  , toolCallArgs :: !Value
  -- ^ The parsed arguments of the call.
  , toolCallType :: !Text
  -- ^ The protocol discriminator, always @tool_call@.
  }
  deriving stock (Eq, Show)

-- | One invalid tool call carried by an assembled message.
--
-- A provider that streams arguments which are not JSON produces an invalid
-- call instead of a tool call. The raw argument text and the failure message
-- are kept so a consumer can surface them.
data InvalidToolCall = InvalidToolCall
  { invalidToolCallType :: !Text
  -- ^ The protocol discriminator, always @invalid_tool_call@.
  , invalidToolCallId :: !(Maybe Text)
  -- ^ The identifier of the call, when one was seen.
  , invalidToolCallName :: !(Maybe Text)
  -- ^ The name of the call, when one was seen.
  , invalidToolCallArgs :: !(Maybe Text)
  -- ^ The raw argument text of the call.
  , invalidToolCallError :: !(Maybe Text)
  -- ^ The parse failure of the call.
  }
  deriving stock (Eq, Show)

-- | The content of an assembled message.
--
-- When at least one content block finished, the content is the list of
-- finished blocks in wire index order. When no block finished, the content is
-- the accumulated text of the call.
data MessageContent
  = MessageBlocks ![ContentBlock]
  -- ^ The finished blocks of the message, in wire index order.
  | MessageText !Text
  -- ^ The accumulated text of a call that finished no block.
  deriving stock (Eq, Show)

-- | The message assembled from the events of a call.
--
-- The message keeps its identifier, the finished blocks with their wire
-- index, the text, the minimal tool calls, the invalid tool calls, the
-- response metadata, the usage and the additional keyword arguments of the
-- call.
data Message = Message
  { messageId :: !(Maybe Text)
  -- ^ The identifier of the message.
  , messageContent :: !MessageContent
  -- ^ The finished content blocks of the message, or its accumulated text.
  , messageText :: !Text
  -- ^ The authoritative text of the text blocks in wire index order.
  , messageToolCalls :: ![ToolCall]
  -- ^ The minimal client tool calls of the message.
  , messageInvalidToolCalls :: ![InvalidToolCall]
  -- ^ The invalid tool calls of the message.
  , messageResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata of the message start and finish.
  , messageUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The token usage reported on the message finish.
  , messageAdditionalKwargs :: !(Map Text Value)
  -- ^ The additional keyword arguments of the message finish.
  }
  deriving stock (Eq, Show)

-- | The accumulated state of one content block of a call.
--
-- The driver keeps one slot per wire index. A start stores the block
-- skeleton, a delta appends to the text, reasoning or argument slices of the
-- slot, a data delta appends a data item, a snapshot merges its fields and a
-- legacy block replaces the current block. A finish stores the authoritative
-- block and, for a text block, replaces the text seen from the deltas. A
-- block that streams a delta without a start still gets a slot, so a late
-- argument delta is assembled at the message finish.
data BlockSlot = BlockSlot
  { slotStart :: !(Maybe ContentBlock)
  -- ^ The most recent start of the block, when one was seen.
  , slotText :: !Text
  -- ^ The authoritative text of the block.
  , slotReasoning :: !Text
  -- ^ The authoritative reasoning of the block.
  , slotArgs :: !Text
  -- ^ The argument slices of a tool call block.
  , slotData :: ![Value]
  -- ^ The data items of the block, in arrival order.
  , slotSnapshot :: !(Map Text Value)
  -- ^ The merged snapshot fields of the block.
  , slotLegacy :: !(Maybe ContentBlock)
  -- ^ The most recent legacy block delta of the block.
  , slotFinished :: !(Maybe ContentBlock)
  -- ^ The finished block, when the block finished.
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
  textProjection <-
    newTextProjection
      stateVar
      source
      constructorId
      textDelta
      finishedText
      messageTextOf
  reasoningProjection <-
    newTextProjection
      stateVar
      source
      constructorId
      reasoningDelta
      finishedReasoning
      reasoningTextOf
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

-- | Close a call stream, calling the source close action once.
--
-- The close is idempotent: the first call marks the stream closed and releases
-- the source, and every later call does nothing. A closed stream never pulls
-- the source again and emits no message finish. Reading a projection or the
-- assembled message after a close that arrived before the message finish fails
-- with 'ModelStreamClosed'; a close after the message finish keeps the
-- assembled message and the end of the call.
closeModelStream :: ChatModelStream -> IO ()
closeModelStream = modelStreamClose

-- | The selector of a text delta.
textDelta :: Delta -> Maybe Text
textDelta (TextDelta text) = Just text
textDelta _ = Nothing

-- | The selector of a reasoning delta.
reasoningDelta :: Delta -> Maybe Text
reasoningDelta (ReasoningDelta reasoning) = Just reasoning
reasoningDelta _ = Nothing

-- | The authoritative text of a finished block, when the block carries text.
finishedText :: ContentBlock -> Maybe Text
finishedText (TextBlock block) = Just (textBlockText block)
finishedText (NonStandardBlock _) = Nothing

-- | The authoritative reasoning of a finished block, when the block carries
-- reasoning.
--
-- A reasoning block is a non-standard block until the content-blocks change
-- supplies its own arm, so the reasoning field is read from the block value.
finishedReasoning :: ContentBlock -> Maybe Text
finishedReasoning (NonStandardBlock block) =
  reasoningValue (nonStandardBlockValue block)
finishedReasoning (TextBlock _) = Nothing

-- | Read the reasoning field of a non-standard reasoning block.
reasoningValue :: Value -> Maybe Text
reasoningValue (Object objectValue) =
  case (KeyMap.lookup "type" objectValue, KeyMap.lookup "reasoning" objectValue) of
    (Just (String blockType), Just (String reasoning))
      | blockType == "reasoning" -> Just reasoning
    _ -> Nothing
reasoningValue _ = Nothing

-- | Whether a slot finished with a text block.
slotFinishedTextBlock :: BlockSlot -> Bool
slotFinishedTextBlock slot = case slotFinished slot of
  Just TextBlock {} -> True
  _ -> False

-- | Build a text projection over the shared log.
--
-- Each delta of the kind is yielded as it arrives. A finish that extends the
-- text already seen for its block yields the new tail as one last delta; a
-- finish that does not extend it yields nothing and still replaces the
-- authoritative value of the block. The final value is the per-block text in
-- ascending wire index order.
newTextProjection ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  (Delta -> Maybe Text) ->
  (ContentBlock -> Maybe Text) ->
  ([StreamEvent] -> Text) ->
  IO TextProjection
newTextProjection stateVar source constructorId select selectFinish selectFinal = do
  offsetRef <- newIORef 0
  seenRef <- newIORef Map.empty
  let next = do
        offset <- readIORef offsetRef
        event <- readEventAt stateVar source constructorId offset
        case event of
          Nothing -> pure Nothing
          Just appended -> do
            writeIORef offsetRef (offset + 1)
            case appended of
              ContentBlockDelta index delta -> case select delta of
                Just text -> do
                  modifyIORef'
                    seenRef
                    (Map.insertWith (\newText oldText -> oldText <> newText) index text)
                  pure (Just text)
                Nothing -> next
              ContentBlockFinish index block -> case selectFinish block of
                Just authoritative -> do
                  seen <- readIORef seenRef
                  let previous = Map.findWithDefault Text.empty index seen
                      tailText = Text.drop (Text.length previous) authoritative
                  writeIORef seenRef (Map.insert index authoritative seen)
                  if Text.isPrefixOf previous authoritative && previous /= authoritative
                    then pure (Just tailText)
                    else next
                Nothing -> next
              _ -> next
      final = do
        events <- drainEventLog stateVar source constructorId
        pure (selectFinal events)
  pure TextProjection
    { textProjectionNext = next
    , textProjectionFinal = final
    }

-- | The projection state of one tool call block.
--
-- The state keeps the identity last seen on the block start or a snapshot,
-- the accumulated argument text and whether the call has stopped extending.
-- A server call keeps its arguments here too but never yields a chunk.
data ToolCallState = ToolCallState
  { toolCallStateId :: !(Maybe Text)
  -- ^ The identifier last seen on a start or a snapshot.
  , toolCallStateName :: !(Maybe Text)
  -- ^ The name last seen on a start or a snapshot.
  , toolCallStateArgs :: !Text
  -- ^ The accumulated argument text of the call.
  , toolCallStateQuiet :: !Bool
  -- ^ Whether the arguments stopped extending the last yielded value.
  , toolCallStateServer :: !Bool
  -- ^ Whether the block is a server tool call.
  , toolCallStateSeenStart :: !Bool
  -- ^ Whether the block start was seen.
  , toolCallStateProviderIndex :: !(Maybe Int)
  -- ^ The provider index last seen on a start or a snapshot.
  }
  deriving stock (Eq, Show)

-- | The empty projection state of a tool call block.
emptyToolCallState :: ToolCallState
emptyToolCallState =
  ToolCallState
    { toolCallStateId = Nothing
    , toolCallStateName = Nothing
    , toolCallStateArgs = Text.empty
    , toolCallStateQuiet = False
    , toolCallStateServer = False
    , toolCallStateSeenStart = False
    , toolCallStateProviderIndex = Nothing
    }

-- | Build a tool call projection over the shared log.
--
-- A client tool call yields one chunk per new argument slice, carrying the id
-- and name last seen on its start or a snapshot. A slice is yielded only when
-- the accumulated arguments extend the last yielded value: a snapshot that
-- does not start with the held arguments marks the call quiet until its
-- finish. A delta whose block never started yields nothing and is still
-- assembled at the message finish, and a server tool call appends without
-- yielding. The final value is the assembled client calls.
newToolCallProjection ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  IO ToolCallProjection
newToolCallProjection stateVar source constructorId = do
  offsetRef <- newIORef 0
  statesRef <- newIORef Map.empty
  let next = do
        offset <- readIORef offsetRef
        event <- readEventAt stateVar source constructorId offset
        case event of
          Nothing -> pure Nothing
          Just appended -> do
            writeIORef offsetRef (offset + 1)
            stepToolCall statesRef appended next
      final = do
        events <- drainEventLog stateVar source constructorId
        pure (assembleToolCalls events)
  pure ToolCallProjection
    { toolCallProjectionNext = next
    , toolCallProjectionFinal = final
    }

-- | Advance the tool call projection by one event.
stepToolCall ::
  IORef (Map BlockIndex ToolCallState) ->
  StreamEvent ->
  IO (Maybe ToolCallChunk) ->
  IO (Maybe ToolCallChunk)
stepToolCall statesRef event next = case event of
  ContentBlockStart index block ->
    case toolCallStartFields block of
      Nothing -> next
      Just (isServer, fields) -> do
        let merged = mergeToolCallFields fields emptyToolCallState
            state =
              merged
                { toolCallStateSeenStart = True
                , toolCallStateServer = isServer
                }
            startArguments = mapTextField "args" fields
        modifyIORef' statesRef (Map.insert index state)
        case (isServer, startArguments) of
          (False, Just arguments) | not (Text.null arguments) ->
            pure (Just (toolCallChunkOf state (Just arguments)))
          _ -> next
  ContentBlockDelta index delta -> case delta of
    ToolCallArgsDelta arguments ->
      applyToolCallArgsDelta statesRef index arguments next
    BlockSnapshotDelta fields ->
      applyToolCallSnapshot statesRef index fields next
    _ -> next
  _ -> next

-- | Append an argument delta to its block and yield the slice when it is new.
applyToolCallArgsDelta ::
  IORef (Map BlockIndex ToolCallState) ->
  BlockIndex ->
  Text ->
  IO (Maybe ToolCallChunk) ->
  IO (Maybe ToolCallChunk)
applyToolCallArgsDelta statesRef index arguments next = do
  states <- readIORef statesRef
  case Map.lookup index states of
    Just state
      | toolCallStateSeenStart state -> do
          let updated =
                state {toolCallStateArgs = toolCallStateArgs state <> arguments}
          modifyIORef' statesRef (Map.insert index updated)
          if toolCallStateServer state
            || toolCallStateQuiet state
            || Text.null arguments
            then next
            else pure (Just (toolCallChunkOf updated (Just arguments)))
    _ -> next

-- | Merge an argument snapshot into its block and yield its new tail.
applyToolCallSnapshot ::
  IORef (Map BlockIndex ToolCallState) ->
  BlockIndex ->
  Map Text Value ->
  IO (Maybe ToolCallChunk) ->
  IO (Maybe ToolCallChunk)
applyToolCallSnapshot statesRef index fields next =
  case mapTextField "type" fields of
    Just "tool_call_chunk" ->
      updateToolCallSnapshot statesRef index fields False next
    Just "server_tool_call_chunk" ->
      updateToolCallSnapshot statesRef index fields True next
    _ -> next

-- | Update the state of a snapshot and yield only the part that extends it.
updateToolCallSnapshot ::
  IORef (Map BlockIndex ToolCallState) ->
  BlockIndex ->
  Map Text Value ->
  Bool ->
  IO (Maybe ToolCallChunk) ->
  IO (Maybe ToolCallChunk)
updateToolCallSnapshot statesRef index fields isServer next = do
  states <- readIORef statesRef
  let existing = Map.findWithDefault emptyToolCallState index states
      held = toolCallStateArgs existing
      merged = mergeToolCallFields fields existing
      updated =
        merged
          { toolCallStateServer = isServer || toolCallStateServer existing
          }
      snapshotArguments = mapTextField "args" fields
  case (toolCallStateSeenStart existing, snapshotArguments) of
    (False, _) -> do
      modifyIORef' statesRef (Map.insert index updated)
      next
    (True, _) | toolCallStateServer updated -> do
      modifyIORef' statesRef (Map.insert index updated)
      next
    (True, Just arguments)
      | not (Text.isPrefixOf held arguments) -> do
          modifyIORef'
            statesRef
            (Map.insert index updated {toolCallStateQuiet = True})
          next
      | Text.length arguments > Text.length held
          && not (toolCallStateQuiet existing) -> do
          modifyIORef' statesRef (Map.insert index updated)
          pure
            ( Just
                ( toolCallChunkOf
                    updated
                    (Just (Text.drop (Text.length held) arguments))
                )
            )
      | otherwise -> do
          modifyIORef' statesRef (Map.insert index updated)
          next
    (True, Nothing) -> do
      modifyIORef' statesRef (Map.insert index updated)
      next

-- | Merge the fields of a start or a snapshot into a tool call state.
mergeToolCallFields :: Map Text Value -> ToolCallState -> ToolCallState
mergeToolCallFields fields state =
  state
    { toolCallStateId = mapTextField "id" fields <|> toolCallStateId state
    , toolCallStateName = mapTextField "name" fields <|> toolCallStateName state
    , toolCallStateArgs =
        maybe (toolCallStateArgs state) id (mapTextField "args" fields)
    , toolCallStateProviderIndex =
        mapIntField "index" fields <|> toolCallStateProviderIndex state
    }

-- | The chunk yielded by a tool call state.
toolCallChunkOf :: ToolCallState -> Maybe Text -> ToolCallChunk
toolCallChunkOf state arguments =
  ToolCallChunk
    { toolCallChunkId = toolCallStateId state
    , toolCallChunkName = toolCallStateName state
    , toolCallChunkArgs = arguments
    , toolCallChunkIndex = toolCallStateProviderIndex state
    }

-- | The type and fields of a tool call start block.
toolCallStartFields :: ContentBlock -> Maybe (Bool, Map Text Value)
toolCallStartFields block = do
  blockType <- mapTextField "type" (contentBlockFields block)
  case blockType of
    "tool_call_chunk" -> Just (False, contentBlockFields block)
    "server_tool_call_chunk" -> Just (True, contentBlockFields block)
    _ -> Nothing

-- | The argument snapshot of a tool call block delta.
toolCallSnapshotArguments :: Map Text Value -> Maybe Text
toolCallSnapshotArguments fields = case mapTextField "type" fields of
  Just "tool_call_chunk" -> mapTextField "args" fields
  Just "server_tool_call_chunk" -> mapTextField "args" fields
  _ -> Nothing

-- | The fields of a content block when it is a non-standard JSON object.
contentBlockFields :: ContentBlock -> Map Text Value
contentBlockFields (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue ->
      Map.fromList
        [ (Key.toText key, value)
        | (key, value) <- KeyMap.toList objectValue
        ]
    _ -> Map.empty
contentBlockFields (TextBlock _) = Map.empty

-- | Read a text field of a JSON object.
mapTextField :: Text -> Map Text Value -> Maybe Text
mapTextField key fields = case Map.lookup key fields of
  Just (String text) -> Just text
  _ -> Nothing

-- | Read an integer field of a JSON object.
mapIntField :: Text -> Map Text Value -> Maybe Int
mapIntField key fields = case Map.lookup key fields of
  Just value -> case fromJSON value of
    Success integer -> Just integer
    Error _ -> Nothing
  Nothing -> Nothing

-- | Assemble the client tool calls of a finished call.
--
-- A finished tool call block carries the parsed arguments. A call that never
-- finished falls back to the argument slices accumulated in its slot, so an
-- argument delta whose start was never seen is still assembled.
assembleToolCalls :: [StreamEvent] -> [ToolCall]
assembleToolCalls events =
  [ toolCall
  | (_, slot) <- Map.toAscList (accumulateBlocks events)
  , Just toolCall <- [slotToolCall slot]
  ]

-- | Read one tool call from a block slot.
slotToolCall :: BlockSlot -> Maybe ToolCall
slotToolCall slot =
  case slotFinished slot >>= finishedToolCall of
    Just toolCall -> Just toolCall
    Nothing -> unfinishedToolCall slot

-- | Read a client tool call from a finished block.
finishedToolCall :: ContentBlock -> Maybe ToolCall
finishedToolCall block = do
  blockType <- mapTextField "type" (contentBlockFields block)
  if blockType == "server_tool_call" || blockType == "server_tool_call_chunk"
    then Nothing
    else
      if blockType == "tool_call" || blockType == "tool_call_chunk"
        then do
          let fields = contentBlockFields block
          identifier <- mapTextField "id" fields
          name <- mapTextField "name" fields
          arguments <- parseArgumentsValue (Map.lookup "args" fields)
          pure
            ToolCall
              { toolCallId = identifier
              , toolCallName = name
              , toolCallArgs = arguments
              , toolCallType = "tool_call"
              }
        else Nothing

-- | Read a client tool call from the slices of a block that never finished.
unfinishedToolCall :: BlockSlot -> Maybe ToolCall
unfinishedToolCall slot = do
  (isServer, startFields) <- slotStart slot >>= toolCallStartFields
  if isServer
    then Nothing
    else do
      let snapshot = slotSnapshot slot
      identifier <-
        mapTextField "id" snapshot <|> mapTextField "id" startFields
      name <-
        mapTextField "name" snapshot <|> mapTextField "name" startFields
      arguments <- parseArgumentsValue (Just (String (slotArgs slot)))
      pure
        ToolCall
          { toolCallId = identifier
          , toolCallName = name
          , toolCallArgs = arguments
          , toolCallType = "tool_call"
          }

-- | Assemble the invalid tool calls of a finished call.
--
-- A finished invalid tool call block keeps its identifier, its name, the raw
-- argument text and the parse failure. Only finished blocks are projected;
-- an unfinished call stays on the arguments of its tool call slot.
assembleInvalidToolCalls :: [StreamEvent] -> [InvalidToolCall]
assembleInvalidToolCalls events =
  [ invalidToolCall
  | (_, slot) <- Map.toAscList (accumulateBlocks events)
  , Just block <- [slotFinished slot]
  , Just invalidToolCall <- [finishedInvalidToolCall block]
  ]

-- | Read an invalid tool call from a finished block.
finishedInvalidToolCall :: ContentBlock -> Maybe InvalidToolCall
finishedInvalidToolCall block = do
  blockType <- mapTextField "type" (contentBlockFields block)
  case blockType of
    "invalid_tool_call" -> do
      let fields = contentBlockFields block
      pure
        InvalidToolCall
          { invalidToolCallType = "invalid_tool_call"
          , invalidToolCallId = mapTextField "id" fields
          , invalidToolCallName = mapTextField "name" fields
          , invalidToolCallArgs = mapTextField "args" fields
          , invalidToolCallError = mapTextField "error" fields
          }
    _ -> Nothing

-- | Parse the arguments of a finished tool call block.
parseArgumentsValue :: Maybe Value -> Maybe Value
parseArgumentsValue Nothing = Just (Object KeyMap.empty)
parseArgumentsValue (Just value@(Object _)) = Just value
parseArgumentsValue (Just value@(Array _)) = Just value
parseArgumentsValue (Just (String text)) = parseArgumentsText text
parseArgumentsValue _ = Nothing

-- | Parse an argument string as JSON.
parseArgumentsText :: Text -> Maybe Value
parseArgumentsText = decodeStrict' . encodeUtf8

-- | Read the event at an offset, pulling the source when the log is behind.
readEventAt ::
  MVar StreamState ->
  EventSource ->
  Maybe Text ->
  Int ->
  IO (Maybe StreamEvent)
readEventAt stateVar source constructorId offset =
  modifyMVar stateVar $ \state ->
    if streamClosed state && not (streamMessageDone state)
      then throwIO ModelStreamClosed
      else
        if offset < Seq.length (streamEvents state)
          then pure (state, Just (Seq.index (streamEvents state) offset))
          else
            if streamSourceDone state || streamMessageDone state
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
    if streamClosed state
      then pure state
      else do
        eventSourceClose source
        pure
          state
            { streamClosed = True
            , streamSourceClosed = True
            }

-- | Build the message from the events of a finished call.
--
-- The content is the finished blocks in ascending wire index order, each
-- carrying its index, or the accumulated text when no block finished. The
-- text is derived from the per-block slots, not from the arrival order of the
-- deltas, so a corrected or out-of-order finish lands on its own block. The
-- response metadata merges the start hints, the finish metadata, the finish
-- fields and the pinned @output_version@, in that order, so the last layer
-- wins. The message also keeps its minimal tool calls, invalid tool calls,
-- usage and additional keyword arguments.
assembleMessage :: Maybe Text -> [StreamEvent] -> Message
assembleMessage constructorId events =
  let finishedBlocks =
        [ withBlockIndex index block
        | (index, slot) <- Map.toAscList (accumulateBlocks events)
        , Just block <- [slotFinished slot]
        ]
      text = messageTextOf events
      content =
        if null finishedBlocks
          then MessageText text
          else MessageBlocks finishedBlocks
  in Message
       { messageId = messageStartIdOf events <|> constructorId
       , messageContent = content
       , messageText = text
       , messageToolCalls = assembleToolCalls events
       , messageInvalidToolCalls = assembleInvalidToolCalls events
       , messageResponseMetadata = assembleResponseMetadata events
       , messageUsageMetadata = messageFinishUsageOf events
       , messageAdditionalKwargs = messageFinishAdditionalKwargsOf events
       }

-- | Accumulate the block state of a call from its event log.
--
-- The map is keyed by wire index. A delta, data item, snapshot or legacy
-- block creates the slot of its index when the block never started, which is
-- the rule that an argument delta without a seen start is still assembled at
-- the message finish. A finish stores the authoritative block and replaces the
-- text it carries.
accumulateBlocks :: [StreamEvent] -> Map BlockIndex BlockSlot
accumulateBlocks = List.foldl' step Map.empty
  where
    step slots event = case event of
      ContentBlockStart index block ->
        Map.alter (Just . startSlot block) index slots
      ContentBlockDelta index delta ->
        Map.alter (Just . deltaSlot delta) index slots
      ContentBlockFinish index block ->
        Map.alter (Just . finishSlot block) index slots
      MessageStart {} -> slots
      MessageFinish {} -> slots

-- | Store a block start in its slot.
startSlot :: ContentBlock -> Maybe BlockSlot -> BlockSlot
startSlot block slot =
  let current = maybe emptyBlockSlot id slot
      startArguments = do
        (_, fields) <- toolCallStartFields block
        mapTextField "args" fields
  in current
       { slotStart = Just block
       , slotArgs = maybe (slotArgs current) id startArguments
       }

-- | Append a delta to the slot of its block.
deltaSlot :: Delta -> Maybe BlockSlot -> BlockSlot
deltaSlot delta slot =
  let current = maybe emptyBlockSlot id slot
  in case delta of
       TextDelta text -> current {slotText = slotText current <> text}
       ReasoningDelta reasoning ->
         current {slotReasoning = slotReasoning current <> reasoning}
       ToolCallArgsDelta arguments ->
         current {slotArgs = slotArgs current <> arguments}
       DataDelta value -> current {slotData = slotData current <> [value]}
       BlockSnapshotDelta fields ->
         current
           { slotSnapshot = Map.union fields (slotSnapshot current)
           , slotArgs =
               maybe
                 (slotArgs current)
                 id
                 (toolCallSnapshotArguments fields)
           }
       LegacyBlockDelta block -> current {slotLegacy = Just block}

-- | Store a finished block and replace the authoritative text and reasoning it
-- carries.
finishSlot :: ContentBlock -> Maybe BlockSlot -> BlockSlot
finishSlot block slot =
  let current = maybe emptyBlockSlot id slot
      authoritativeText = case block of
        TextBlock textBlock -> textBlockText textBlock
        NonStandardBlock _ -> slotText current
      authoritativeReasoning =
        maybe (slotReasoning current) id (finishedReasoning block)
  in current
       { slotFinished = Just block
       , slotText = authoritativeText
       , slotReasoning = authoritativeReasoning
       }

-- | The empty slot of a block that no event named yet.
emptyBlockSlot :: BlockSlot
emptyBlockSlot =
  BlockSlot
    { slotStart = Nothing
    , slotText = Text.empty
    , slotReasoning = Text.empty
    , slotArgs = Text.empty
    , slotData = []
    , slotSnapshot = Map.empty
    , slotLegacy = Nothing
    , slotFinished = Nothing
    }

-- | Put the wire index of a block on its finished content block.
withBlockIndex :: BlockIndex -> ContentBlock -> ContentBlock
withBlockIndex index block = case block of
  TextBlock textBlock ->
    TextBlock textBlock {textBlockIndex = Just index}
  NonStandardBlock nonStandard ->
    NonStandardBlock nonStandard {nonStandardBlockIndex = Just index}

-- | The message-wide text of a call.
--
-- The authoritative text of the text blocks is concatenated in ascending wire
-- index order. When no indexed text block arrived, the text deltas from zero
-- are summed instead.
messageTextOf :: [StreamEvent] -> Text
messageTextOf events =
  let slots =
        [ slot
        | slot <- Map.elems (accumulateBlocks events)
        , not (Text.null (slotText slot)) || slotFinishedTextBlock slot
        ]
  in if null slots
       then concatDeltas textDelta events
       else Text.concat (map slotText slots)

-- | The message-wide reasoning of a call, with the same per-block rule.
reasoningTextOf :: [StreamEvent] -> Text
reasoningTextOf events =
  let slots =
        [ slot
        | slot <- Map.elems (accumulateBlocks events)
        , not (Text.null (slotReasoning slot))
        ]
  in if null slots
       then concatDeltas reasoningDelta events
       else Text.concat (map slotReasoning slots)

-- | Sum the deltas of one kind in arrival order.
concatDeltas :: (Delta -> Maybe Text) -> [StreamEvent] -> Text
concatDeltas select events =
  Text.concat
    [ text
    | ContentBlockDelta _ delta <- events
    , Just text <- [select delta]
    ]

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

-- | The finish fields of the first message finish.
messageFinishFieldsOf :: [StreamEvent] -> FinishFields
messageFinishFieldsOf events =
  case [fields | MessageFinish _ _ fields _ <- events] of
    (fields : _) -> fields
    [] -> FinishFields Nothing Nothing Nothing

-- | The additional keyword arguments of the first message finish.
messageFinishAdditionalKwargsOf :: [StreamEvent] -> Map Text Value
messageFinishAdditionalKwargsOf events =
  case [kwargs | MessageFinish _ _ _ kwargs <- events] of
    (kwargs : _) -> kwargs
    [] -> Map.empty

-- | The response metadata of an assembled message.
--
-- The start contributes only its @provider@ and @model@ hints, renamed to
-- @model_provider@ and @model_name@. The finish metadata follows, then the
-- three finish fields, then the pinned @output_version@ @v1@ last. The merge
-- is left-biased, so the list is written from the highest precedence to the
-- lowest; in particular the pinned version replaces whatever version the
-- provider advertised.
assembleResponseMetadata :: [StreamEvent] -> Map Text Value
assembleResponseMetadata events =
  Map.unions
    [ Map.singleton "output_version" (String "v1")
    , finishFieldsMetadataOf events
    , messageFinishMetadataOf events
    , startResponseMetadataOf events
    ]

-- | The provider and model hints of the message start, as response metadata.
startResponseMetadataOf :: [StreamEvent] -> Map Text Value
startResponseMetadataOf events =
  Map.fromList $
    maybe
      []
      (\provider -> [("model_provider", String provider)])
      (mapTextField "provider" metadata)
      <> maybe
        []
        (\model -> [("model_name", String model)])
        (mapTextField "model" metadata)
  where
    metadata = messageStartMetadataOf events

-- | The three finish fields as response metadata, each only when present.
finishFieldsMetadataOf :: [StreamEvent] -> Map Text Value
finishFieldsMetadataOf events =
  let FinishFields raw normalized state = messageFinishFieldsOf events
  in Map.fromList $
       maybe [] (\reason -> [("finish_reason", String reason)]) raw
         <> maybe
           []
           (\reason -> [("normalized_finish_reason", String reason)])
           normalized
         <> maybe [] (\value -> [("finish_state", String value)]) state
