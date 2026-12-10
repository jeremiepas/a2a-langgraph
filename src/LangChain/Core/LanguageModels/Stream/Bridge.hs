-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The compatibility bridge from provider chunks to protocol events.
--
-- Ported from @libs/core/langchain_core/language_models/_compat_bridge.py@ of
-- @langchain-core@ 1.8.6. This module provides the start skeleton, the block
-- ledger and the chunk stream. A content block start carries the correlation
-- and small metadata of its block, but not its heavy payload: inline media, parsed
-- tool call arguments, arbitrary non-standard values and the other fields that
-- the finish carries in full. The bridge builds a start with 'startSkeleton'
-- and finishes the block with the complete payload.
--
-- 'chunksToEvents' groups the pieces of a block by its source index, or by its
-- type and position when it has none, and renumbers every block to a sequential
-- wire index from @0@ in first-seen order. It emits the message start, a block
-- start and its deltas as the block is first seen, the finish of every open
-- block in first-seen order at the end of the chunks, and the message finish.
-- The stream form returns the events with the gateway side channel of the
-- call, and 'chunksToEventList' is the same bridge over a list of chunks.
--
-- 'streamChatModelEvents' is the adapter over the bridge: it pulls the model's
-- chunks under the caller's run manager, returns the same events, and reports
-- the end or the error of the call exactly once.
module LangChain.Core.LanguageModels.Stream.Bridge
  ( MessageChunk (..)
  , BridgedEvents (..)
  , startSkeleton
  , finalizeBlock
  , chunksToEvents
  , chunksToEventList
  , chunksToMessage
  , messageToEvents
  , bridgeChunk
  , streamChatModelEvents
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, catch, throwIO, toException, try)
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.Types (Result (..), fromJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.Callbacks.Manager
  ( RunManager
  , llmEnd
  , llmError
  )
import LangChain.Core.LanguageModels.ChatModels
  ( CallOptions
  , ChatModel
  , ChatModelStreamError (..)
  , ModelInput
  )
import qualified LangChain.Core.LanguageModels.ChatModels as Chat
import LangChain.Core.LanguageModels.Stream.Finish (finishFields)
import LangChain.Core.LanguageModels.Stream.Model
  ( ChatModelStream (..)
  , EventSource (..)
  , InvalidToolCall (..)
  , Message (..)
  , MessageContent (..)
  , ModelStreamError (..)
  , Stream (..)
  , newChatModelStream
  )
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex (..)
  , ContentBlock (..)
  , Delta (..)
  , NonStandardContentBlock (..)
  , StreamEvent (..)
  , TextContentBlock (..)
  , UsageMetadata (..)
  )

-- | One chunk of a streamed assistant message, in the shape the bridge reads.
--
-- A chunk carries the content blocks seen in one pull, the identifier the
-- producer set on the message, and the response metadata, usage and additional
-- keyword arguments that accumulate across the chunks of a call. The source
-- index of a block lives on the block itself, so the bridge can group the
-- pieces of a block without a separate side table. 'streamChatModelEvents'
-- builds it from a chunk of "LangChain.Core.LanguageModels.ChatModels" with
-- 'bridgeChunk'.
data MessageChunk = MessageChunk
  { messageChunkContent :: ![ContentBlock]
  -- ^ The content blocks of the chunk, in provider order.
  , messageChunkId :: !(Maybe Text)
  -- ^ The identifier of the message, when the producer set one.
  , messageChunkResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata the provider set on the chunk.
  , messageChunkUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The token usage of the chunk, when the provider reported one.
  , messageChunkAdditionalKwargs :: !(Map Text Value)
  -- ^ The additional keyword arguments the provider set on the chunk.
  }
  deriving stock (Eq, Show)

-- | The identity of a block across the chunks of a call.
--
-- The explicit source index wins when the block carries one; an integer and a
-- string index stay distinct so a provider value such as @rs_a@ never collides
-- with a block at integer position @0@. A block without an index is keyed by
-- its type and its position in the chunk.
data BlockKey
  = BlockKeyIndex !BlockIndex
  -- ^ The explicit source index of the block.
  | BlockKeyPosition !Text !Int
  -- ^ The type and position of a block without an index.
  deriving stock (Eq, Ord, Show)

-- | The block ledger of one call.
--
-- The ledger assigns the next integer wire index to a new key and reuses the
-- index of a repeated key. It also keeps the keys in first-seen order, which is
-- the order in which the open blocks finish.
data BlockKeyLedger = BlockKeyLedger
  { ledgerNext :: !Int
  -- ^ The next fresh wire index.
  , ledgerEntries :: !(Map BlockKey (BlockIndex, ContentBlock))
  -- ^ The wire index and accumulated block of every key seen so far.
  , ledgerOrder :: ![BlockKey]
  -- ^ The keys in first-seen order.
  }

-- | The empty ledger of a call.
emptyLedger :: BlockKeyLedger
emptyLedger = BlockKeyLedger 0 Map.empty []

-- | The accumulating state of the chunk stream.
data BridgeState = BridgeState
  { bridgeLedger :: !BlockKeyLedger
  -- ^ The block ledger of the call.
  , bridgeResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata merged across the chunks.
  , bridgeUsage :: !(Maybe UsageMetadata)
  -- ^ The token usage accumulated across the chunks.
  , bridgeAdditionalKwargs :: !(Map Text Value)
  -- ^ The additional keyword arguments merged across the chunks.
  }

-- | The empty state of the chunk stream.
emptyBridgeState :: BridgeState
emptyBridgeState = BridgeState emptyLedger Map.empty Nothing Map.empty

-- | The events of a chunk stream and the gateway metadata kept out of band.
--
-- The stream yields the ordered events a consumer projects, and the gateway
-- metadata action returns the provider's @lc_gateway_metadata@ once the input
-- has been consumed. The metadata never enters the events.
data BridgedEvents = BridgedEvents
  { bridgedStream :: !(Stream StreamEvent)
  -- ^ The ordered events of the call.
  , bridgedGatewayMetadata :: IO (Maybe Value)
  -- ^ The gateway metadata the bridge kept out of the events.
  }

-- | Turn a chunk stream into the ordered events of a call.
--
-- An empty stream produces no event. Otherwise the first chunk supplies the
-- message start: the producer identifier when it set one, the given identifier
-- otherwise, and only the @model_provider@ to @provider@ and @model_name@ to
-- @model@ hints of its response metadata. Every block is started the first time
-- its source key is seen, with the skeleton of 'startSkeleton', and a text,
-- reasoning, tool call argument or data slice becomes a delta on the same wire
-- index. At the end of the chunks every open block finishes in first-seen order
-- with 'finalizeBlock', and the message finishes with the merged response
-- metadata, the accumulated usage, the finish fields and the additional keyword
-- arguments. The gateway's @lc_gateway_metadata@ never enters the events;
-- 'bridgedGatewayMetadata' returns it out of band.
--
-- The chunks are pulled as the events are consumed: the first pull reads the
-- first chunk and returns the message start, later pulls read the next chunk,
-- and the pull after the last chunk finishes the open blocks and the message. A
-- consumer that closes early leaves the remaining chunks unread, and the same
-- chunks still yield the same events a list of them yields with
-- 'chunksToEventList'.
chunksToEvents :: Maybe Text -> Stream MessageChunk -> IO BridgedEvents
chunksToEvents messageId chunkStream = do
  queueRef <- newIORef []
  stateRef <- newIORef emptyBridgeState
  chunksRef <- newIORef []
  startedRef <- newIORef False
  doneRef <- newIORef False
  let enqueue events = modifyIORef' queueRef (<> events)
      remember chunk = modifyIORef' chunksRef (chunk :)
      startWith chunk = do
        remember chunk
        enqueue [messageStartFor messageId chunk]
        let (events, state) = stepChunkEvents emptyBridgeState chunk
        writeIORef stateRef state
        enqueue events
      continueWith chunk = do
        remember chunk
        state <- readIORef stateRef
        let (events, state') = stepChunkEvents state chunk
        writeIORef stateRef state'
        enqueue events
      finishCall = do
        state <- readIORef stateRef
        let ledger = bridgeLedger state
            accumulatedBlocks = map snd (Map.elems (ledgerEntries ledger))
        enqueue
          ( finishedBlocks ledger
              <> [messageFinishFor state accumulatedBlocks]
          )
        writeIORef doneRef True
      next = do
        pending <- readIORef queueRef
        case pending of
          (event : rest) -> do
            writeIORef queueRef rest
            pure (Just event)
          [] -> do
            done <- readIORef doneRef
            if done
              then pure Nothing
              else do
                started <- readIORef startedRef
                if started
                  then do
                    more <- streamNext chunkStream
                    case more of
                      Nothing -> finishCall >> next
                      Just chunk -> continueWith chunk >> next
                  else do
                    first <- streamNext chunkStream
                    case first of
                      Nothing -> do
                        writeIORef doneRef True
                        pure Nothing
                      Just chunk -> do
                        writeIORef startedRef True
                        startWith chunk
                        next
  pure
    BridgedEvents
      { bridgedStream = Stream {streamNext = next}
      , bridgedGatewayMetadata =
          gatewayMetadataOf . reverse <$> readIORef chunksRef
      }

-- | Turn a list of chunks into the ordered events of a call.
--
-- This is the list form of 'chunksToEvents': the same chunks give the same
-- events and the same out-of-band gateway metadata. An empty list gives no
-- event and no metadata.
chunksToEventList :: Maybe Text -> [MessageChunk] -> IO ([StreamEvent], Maybe Value)
chunksToEventList messageId chunks = do
  stream <- streamOfList chunks
  bridged <- chunksToEvents messageId stream
  events <- drainStream (bridgedStream bridged)
  gateway <- bridgedGatewayMetadata bridged
  pure (events, gateway)

-- | Drain a pull stream into a list.
drainStream :: Stream a -> IO [a]
drainStream stream = go []
  where
    go completed = do
      next <- streamNext stream
      case next of
        Nothing -> pure (reverse completed)
        Just value -> go (value : completed)

-- | Build a pull stream that yields a fixed list.
streamOfList :: [a] -> IO (Stream a)
streamOfList values = do
  remaining <- newIORef values
  pure
    Stream
      { streamNext = do
          current <- readIORef remaining
          case current of
            [] -> pure Nothing
            (value : rest) -> do
              writeIORef remaining rest
              pure (Just value)
      }

-- | Assemble the message of a chunk stream and return its gateway metadata.
--
-- The message is the one the events of 'chunksToEventList' assemble, so its
-- content, usage, identifier, tool calls and response metadata follow the
-- same rules as a native call. In particular the response metadata is the
-- start hints, then the finish metadata, then the finish fields, then the
-- pinned @output_version@ @v1@ last.
--
-- The gateway side channel is kept out of band: the provider's
-- @lc_gateway_metadata@ is removed from every chunk before the events are
-- built, so neither the events nor the message carry it, and the last object
-- value seen across the chunks is returned here for the caller to promote on
-- its run. A stream that yields no chunk fails the assembled output with
-- 'ModelStreamFinishedWithoutMessage', which is the empty-call rule of the
-- chat-model adapter.
chunksToMessage :: Maybe Text -> [MessageChunk] -> IO (Message, Maybe Value)
chunksToMessage messageId chunks = do
  (events, gateway) <- chunksToEventList messageId chunks
  source <- eventSourceOf events
  stream <- newChatModelStream messageId source
  message <- modelStreamOutput stream
  pure (message, gateway)

-- | Stream a chat model call as the ordered events of a call.
--
-- The chunk stream is obtained from the model under the caller's run manager,
-- so the adapter opens no second run. The chunks are fed to 'chunksToEvents',
-- which pulls them as the events are consumed, so a close before the finish
-- stops the provider instead of draining it. It emits no event for an empty
-- stream; the returned stream then fails its output with 'NoGenerationChunks'.
-- A provider failure is reported once with 'llmError' and rethrown. The source
-- wrapper reports 'llmEnd' once when the message finish reaches a consumer and
-- 'llmError' once when a failure or a close arrives before that finish. A close
-- after the message finish is a no-op and keeps the single end report.
streamChatModelEvents ::
  RunManager ->
  ChatModel ->
  ModelInput ->
  CallOptions ->
  IO ChatModelStream
streamChatModelEvents runManager model input options = do
  chunksRef <- newIORef []
  (base, bridged) <-
    ( do
        pull <- Chat.streamChatModelWithManager runManager model input options
        let bridgedChunks =
              Stream
                { streamNext = do
                    next <- pull
                    case next of
                      Nothing -> pure Nothing
                      Just chunk -> do
                        modifyIORef' chunksRef (chunk :)
                        pure (Just (bridgeChunk chunk))
                }
        bridgedEvents <- chunksToEvents Nothing bridgedChunks
        reportedRef <- newIORef False
        finishSeenRef <- newIORef False
        let chunkCount = length <$> readIORef chunksRef
            endResponse = Chat.chunksLlmResponse . reverse <$> readIORef chunksRef
        stream <-
          newChatModelStream
            Nothing
            ( reportingEventSource
                runManager
                reportedRef
                finishSeenRef
                endResponse
                chunkCount
                (eventSourceFromStream (bridgedStream bridgedEvents))
            )
        pure (stream, bridgedEvents)
    )
      `catch` reportChunkFailure runManager
  pure
    base
      { modelStreamGatewayMetadata = bridgedGatewayMetadata bridged
      , modelStreamOutput =
          modelStreamOutput base
            `catch` \failure -> do
              chunks <- readIORef chunksRef
              translateEmptyCall (length chunks) failure
      }

-- | Read a chunk of a chat model as the chunk the bridge reads.
--
-- The content is the block list of the chunk: a text content is one text block
-- unless it is empty, and every block value becomes a typed text block or a
-- non-standard carrier that keeps its whole value, its identifier and its
-- source index. The tool call chunks of an assistant chunk follow as
-- @tool_call_chunk@ blocks unless the content already holds such blocks. The
-- identifier, the response metadata, the usage and the additional keyword
-- arguments are copied. The total cost of a usage has no field in the stream
-- usage and is dropped.
bridgeChunk :: Chat.MessageChunk -> MessageChunk
bridgeChunk chunk =
  MessageChunk
    { messageChunkContent = contentBlocks <> toolCallBlocks
    , messageChunkId = Chat.messageId message
    , messageChunkResponseMetadata = Chat.messageResponseMetadata message
    , messageChunkUsageMetadata = streamUsage <$> Chat.messageUsageMetadata message
    , messageChunkAdditionalKwargs = Chat.messageAdditionalKwargs message
    }
  where
    message = Chat.messageOfChunk chunk
    contentBlocks = case Chat.messageContent message of
      Chat.TextContent "" -> []
      Chat.TextContent text -> [plainTextBlock text]
      Chat.BlockContent blocks -> map (blockOfValue . Chat.contentBlockToValue) blocks
    hasToolCallChunkBlocks =
      any ((== "tool_call_chunk") . contentBlockType) contentBlocks
    toolCallBlocks = case chunk of
      Chat.AIChunk assistant
        | not hasToolCallChunkBlocks ->
            map toolCallChunkBlock (Chat.aiChunkToolCallChunks assistant)
      _ -> []
    streamUsage usage =
      UsageMetadata
        { usageInputTokens = Chat.usageInputTokens usage
        , usageOutputTokens = Chat.usageOutputTokens usage
        , usageTotalTokens = Chat.usageTotalTokens usage
        , usageInputTokenDetails = Chat.usageInputTokenDetails usage
        , usageOutputTokenDetails = Chat.usageOutputTokenDetails usage
        }

-- | A text block with no annotation, identifier, index or extra field.
plainTextBlock :: Text -> ContentBlock
plainTextBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | Read a content block value of a chat model chunk.
--
-- A string is a text block. An object of type @text@ is a typed text block
-- whose fields other than the text, the annotations, the identifier and the
-- index are its extras. Any other value is a non-standard carrier that keeps
-- the whole value, its identifier and its source index.
blockOfValue :: Value -> ContentBlock
blockOfValue (String text) = plainTextBlock text
blockOfValue value@(Object fields) =
  case (KeyMap.lookup "type" fields, KeyMap.lookup "text" fields) of
    (Just (String "text"), Just (String text)) ->
      TextBlock
        TextContentBlock
          { textBlockText = text
          , textBlockAnnotations =
              case KeyMap.lookup "annotations" fields of
                Just annotations -> case fromJSON annotations of
                  Success parsed -> parsed
                  Error _ -> []
                Nothing -> []
          , textBlockId = identifier
          , textBlockIndex = index
          , textBlockExtras =
              Map.fromList
                [ (Key.toText key, extra)
                | (key, extra) <- KeyMap.toList fields
                , key `notElem` ["type", "text", "annotations", "id", "index"]
                ]
          }
    _ -> carrier
  where
    identifier = case KeyMap.lookup "id" fields of
      Just (String text) -> Just text
      _ -> Nothing
    index = case KeyMap.lookup "index" fields of
      Just indexValue -> case fromJSON indexValue of
        Success parsed -> Just parsed
        Error _ -> Nothing
      Nothing -> Nothing
    carrier =
      NonStandardBlock
        NonStandardContentBlock
          { nonStandardBlockValue = value
          , nonStandardBlockId = identifier
          , nonStandardBlockIndex = index
          }
blockOfValue value =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue = value
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = Nothing
      }

-- | The @tool_call_chunk@ block of a tool call chunk of an assistant chunk.
toolCallChunkBlock :: Chat.ToolCallChunk -> ContentBlock
toolCallChunkBlock toolChunk =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue =
          Object $
            KeyMap.fromList $
              [ ("type", String "tool_call_chunk")
              , ("args", String (maybe "" id (Chat.toolCallChunkArgs toolChunk)))
              ]
                <> maybe [] (\text -> [("id", String text)]) (Chat.toolCallChunkId toolChunk)
                <> maybe [] (\text -> [("name", String text)]) (Chat.toolCallChunkName toolChunk)
                <> maybe
                  []
                  (\position -> [("index", Number (fromIntegral position))])
                  (Chat.toolCallChunkIndex toolChunk)
      , nonStandardBlockId = Chat.toolCallChunkId toolChunk
      , nonStandardBlockIndex = BlockIndexInt <$> Chat.toolCallChunkIndex toolChunk
      }

-- | Report a chunk-stream failure once and rethrow it.
reportChunkFailure :: RunManager -> SomeException -> IO a
reportChunkFailure runManager failure = do
  llmError runManager failure Nothing
  throwIO failure

-- | Build an event source over an event stream with no resource to release.
eventSourceFromStream :: Stream StreamEvent -> EventSource
eventSourceFromStream stream =
  EventSource
    { eventSourceNext = streamNext stream
    , eventSourceClose = pure ()
    }

-- | Wrap an event source with the call callbacks of the adapter.
--
-- The end callback fires when the message finish is pulled. The error callback
-- fires when the source fails, when it ends without a message finish, or when
-- the stream is closed before the finish. A single flag keeps the two
-- callbacks exclusive and at most one of them is reported.
reportingEventSource ::
  RunManager ->
  IORef Bool ->
  IORef Bool ->
  IO Chat.LlmResponse ->
  IO Int ->
  EventSource ->
  EventSource
reportingEventSource runManager reportedRef finishSeenRef endResponse chunkCount inner =
  EventSource
    { eventSourceNext = do
        outcome <- try (eventSourceNext inner) :: IO (Either SomeException (Maybe StreamEvent))
        case outcome of
          Left failure -> do
            reportOnce reportedRef (llmError runManager failure Nothing)
            throwIO failure
          Right Nothing -> do
            finished <- readIORef finishSeenRef
            if finished
              then pure Nothing
              else do
                count <- chunkCount
                reportOnce
                  reportedRef
                  (llmError runManager (missingFinishError count) Nothing)
                pure Nothing
          Right (Just event) -> do
            if isMessageFinishEvent event
              then do
                writeIORef finishSeenRef True
                response <- endResponse
                reportOnce reportedRef (llmEnd runManager response)
              else pure ()
            pure (Just event)
    , eventSourceClose = do
        eventSourceClose inner
        finished <- readIORef finishSeenRef
        if finished
          then pure ()
          else
            reportOnce
              reportedRef
              (llmError runManager (toException ModelStreamClosed) Nothing)
    }

-- | Report a callback only when it has not been reported yet.
reportOnce :: IORef Bool -> IO () -> IO ()
reportOnce reportedRef action = do
  reported <- readIORef reportedRef
  if reported
    then pure ()
    else do
      writeIORef reportedRef True
      action

-- | The failure of a source that ended without a message finish.
missingFinishError :: Int -> SomeException
missingFinishError chunkCount
  | chunkCount == 0 = toException NoGenerationChunks
  | otherwise = toException ModelStreamFinishedWithoutMessage

-- | Translate the empty-call failure to the model stream error.
translateEmptyCall :: Int -> ModelStreamError -> IO Message
translateEmptyCall chunkCount ModelStreamFinishedWithoutMessage
  | chunkCount == 0 = throwIO NoGenerationChunks
translateEmptyCall _ failure = throwIO failure

-- | Whether an event is the one message finish of the call.
isMessageFinishEvent :: StreamEvent -> Bool
isMessageFinishEvent MessageFinish {} = True
isMessageFinishEvent _ = False

-- | Replay an existing message as the event stream of a call.
--
-- A message that comes back whole, from a graph node, a checkpoint or a cache
-- hit, is replayed so its consumers see the same lifecycle a live call
-- produces: a message start, then for every content block a start, its delta
-- when the block has incremental content and its finish, then the message
-- finish. A text or reasoning block yields one delta with its whole content and
-- a tool call chunk yields its arguments as one slice, while an already
-- finalized block yields no delta. The invalid tool calls the assembled message
-- keeps out of its content surface as finished @invalid_tool_call@ blocks, the
-- usage lands on the message finish, and the finish metadata and the additional
-- keyword arguments are preserved. The identifier given to the replay wins over
-- the identifier of the message, and the message start keeps only the provider
-- and model hints of the response metadata.
messageToEvents :: Maybe Text -> Message -> IO [StreamEvent]
messageToEvents overrideId message =
  pure (startEvent : concatMap blockEvents indexedBlocks <> [finishEvent])
  where
    blocks = replayBlocks message
    indexedBlocks = zip [0 ..] blocks
    startEvent =
      MessageStart
        { messageStartId = overrideId <|> messageId message
        , messageStartRole = Just "assistant"
        , messageStartMetadata = startMetadata (messageResponseMetadata message)
        }
    blockEvents (position, block) =
      ContentBlockStart wireIndex (startSkeleton block)
        : ( maybe
              []
              (\delta -> [ContentBlockDelta wireIndex delta])
              (blockDelta block)
              <> [ContentBlockFinish wireIndex (finalizeBlock block)]
          )
      where
        wireIndex = BlockIndexInt position
    finishEvent =
      MessageFinish
        { messageFinishMetadata = messageResponseMetadata message
        , messageFinishUsage = messageUsageMetadata message
        , messageFinishFields =
            finishFields
              (Just (messageResponseMetadata message))
              hasToolCalls
              hasRefusal
        , messageFinishAdditionalKwargs = messageAdditionalKwargs message
        }
    hasToolCalls = not (null (messageToolCalls message))
    hasRefusal = any ((== "refusal") . contentBlockType) blocks

-- | The content blocks a replay emits, in wire order.
--
-- The finished blocks of the assembled message are replayed first, and the
-- invalid tool calls kept beside the content follow them, each as an
-- @invalid_tool_call@ block. A message whose content is the accumulated text
-- of a call that finished no block replays that text as one text block; an
-- empty text replays no block at all.
replayBlocks :: Message -> [ContentBlock]
replayBlocks message =
  contentReplayBlocks (messageContent message)
    <> map invalidToolCallBlock (messageInvalidToolCalls message)

-- | The blocks of the message content.
contentReplayBlocks :: MessageContent -> [ContentBlock]
contentReplayBlocks (MessageBlocks blocks) = blocks
contentReplayBlocks (MessageText text)
  | Text.null text = []
  | otherwise =
      [ TextBlock
          TextContentBlock
            { textBlockText = text
            , textBlockAnnotations = []
            , textBlockId = Nothing
            , textBlockIndex = Nothing
            , textBlockExtras = Map.empty
            }
      ]

-- | Turn an invalid tool call into the finished block of a replay.
invalidToolCallBlock :: InvalidToolCall -> ContentBlock
invalidToolCallBlock invalidCall =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue = Object (KeyMap.fromList fields)
      , nonStandardBlockId = invalidToolCallId invalidCall
      , nonStandardBlockIndex = Nothing
      }
  where
    fields =
      [(Key.fromText "type", String "invalid_tool_call")]
        <> textField "id" (invalidToolCallId invalidCall)
        <> textField "name" (invalidToolCallName invalidCall)
        <> textField "args" (invalidToolCallArgs invalidCall)
        <> textField "error" (invalidToolCallError invalidCall)
    textField key = maybe [] (\value -> [(Key.fromText key, String value)])

-- | Build a source that yields a fixed list of events.
--
-- The bridge is pure, so the assembled-message helper supplies a source that
-- has no resource to release; the close action is a no-op.
eventSourceOf :: [StreamEvent] -> IO EventSource
eventSourceOf events = do
  remaining <- newIORef events
  pure
    EventSource
      { eventSourceNext = do
          current <- readIORef remaining
          case current of
            [] -> pure Nothing
            (event : rest) -> do
              writeIORef remaining rest
              pure (Just event)
      , eventSourceClose = pure ()
      }

-- | The response key the gateway uses for its tracing-only metadata.
gatewayMetadataKey :: Text
gatewayMetadataKey = "lc_gateway_metadata"

-- | Remove the gateway metadata from a response metadata map.
stripGatewayMetadata :: Map Text Value -> Map Text Value
stripGatewayMetadata = Map.delete gatewayMetadataKey

-- | The gateway metadata kept out of band by a chunk stream.
--
-- Only an object value can be promoted, so a non-object value is dropped the
-- way the Python bridge drops it. A later chunk replaces an earlier one, so
-- the last object value across the chunks wins.
gatewayMetadataOf :: [MessageChunk] -> Maybe Value
gatewayMetadataOf chunks =
  case [value | chunk <- chunks, Just value <- [gatewayValueOf chunk], isObject value] of
    [] -> Nothing
    values -> Just (last values)

-- | The raw @lc_gateway_metadata@ value of one chunk, when it carries one.
gatewayValueOf :: MessageChunk -> Maybe Value
gatewayValueOf chunk =
  Map.lookup gatewayMetadataKey (messageChunkResponseMetadata chunk)

-- | Whether a JSON value is an object.
isObject :: Value -> Bool
isObject Object {} = True
isObject _ = False

-- | The message start of a chunk stream.
messageStartFor :: Maybe Text -> MessageChunk -> StreamEvent
messageStartFor streamId chunk =
  MessageStart
    { messageStartId = messageChunkId chunk <|> streamId
    , messageStartRole = Just "assistant"
    , messageStartMetadata = startMetadata (messageChunkResponseMetadata chunk)
    }

-- | The provider and model hints of a chunk metadata, renamed for the start.
startMetadata :: Map Text Value -> Map Text Value
startMetadata metadata =
  Map.fromList $
    maybe
      []
      (\provider -> [("provider", String provider)])
      (mapTextMetadataField "model_provider" metadata)
      <> maybe
        []
        (\model -> [("model", String model)])
        (mapTextMetadataField "model_name" metadata)

-- | Read a text value of a response metadata map.
mapTextMetadataField :: Text -> Map Text Value -> Maybe Text
mapTextMetadataField key metadata = case Map.lookup key metadata of
  Just (String value) -> Just value
  _ -> Nothing

-- | The message finish of a chunk stream.
messageFinishFor :: BridgeState -> [ContentBlock] -> StreamEvent
messageFinishFor state blocks =
  MessageFinish
    { messageFinishMetadata = metadata
    , messageFinishUsage = bridgeUsage state
    , messageFinishFields =
        finishFields (Just metadata) hasToolCalls hasRefusal
    , messageFinishAdditionalKwargs = bridgeAdditionalKwargs state
    }
  where
    metadata = bridgeResponseMetadata state
    hasToolCalls = any isToolCallBlock blocks
    hasRefusal = any ((== "refusal") . contentBlockType) blocks

-- | Whether a block is a client tool call.
isToolCallBlock :: ContentBlock -> Bool
isToolCallBlock block =
  contentBlockType block `elem` ["tool_call", "tool_call_chunk"]

-- | Advance the stream state by one chunk and return its block events.
stepChunkEvents :: BridgeState -> MessageChunk -> ([StreamEvent], BridgeState)
stepChunkEvents state chunk =
  let (events, ledger) =
        List.foldl'
          stepBlock
          ([], bridgeLedger state)
          (zip [0 ..] (messageChunkContent chunk))
  in ( events
     , BridgeState
         { bridgeLedger = ledger
         , bridgeResponseMetadata =
             Map.union
               (stripGatewayMetadata (messageChunkResponseMetadata chunk))
               (bridgeResponseMetadata state)
         , bridgeUsage =
             accumulateUsage
               (bridgeUsage state)
               (messageChunkUsageMetadata chunk)
         , bridgeAdditionalKwargs =
             mergeMetadata
               (bridgeAdditionalKwargs state)
               (messageChunkAdditionalKwargs chunk)
         }
     )

-- | Advance the ledger and the block events by one block of a chunk.
stepBlock ::
  ([StreamEvent], BlockKeyLedger) ->
  (Int, ContentBlock) ->
  ([StreamEvent], BlockKeyLedger)
stepBlock (events, ledger) (position, block) =
  case Map.lookup key (ledgerEntries ledger) of
    Nothing ->
      let wireIndex = BlockIndexInt (ledgerNext ledger)
          ledger' =
            ledger
              { ledgerNext = ledgerNext ledger + 1
              , ledgerEntries =
                  Map.insert key (wireIndex, block) (ledgerEntries ledger)
              , ledgerOrder = ledgerOrder ledger <> [key]
              }
          newEvents =
            ContentBlockStart wireIndex (startSkeleton block)
              : blockDeltaEvents wireIndex block
      in (events <> newEvents, ledger')
    Just (wireIndex, existing) ->
      let accumulated = accumulateBlock existing block
          ledger' =
            ledger
              { ledgerEntries =
                  Map.insert
                    key
                    (wireIndex, accumulated)
                    (ledgerEntries ledger)
              }
      in (events <> blockDeltaEvents wireIndex block, ledger')
  where
    key = blockKey position block

-- | The delta event of a block, when the block carries one.
blockDeltaEvents :: BlockIndex -> ContentBlock -> [StreamEvent]
blockDeltaEvents wireIndex block =
  maybe
    []
    (\delta -> [ContentBlockDelta wireIndex delta])
    (blockDelta block)

-- | The finish event of every open block, in first-seen order.
finishedBlocks :: BlockKeyLedger -> [StreamEvent]
finishedBlocks ledger =
  [ ContentBlockFinish wireIndex (finalizeBlock block)
  | key <- ledgerOrder ledger
  , Just (wireIndex, block) <- [Map.lookup key (ledgerEntries ledger)]
  ]

-- | The source key of a block at a position in its chunk.
blockKey :: Int -> ContentBlock -> BlockKey
blockKey position block = case contentBlockIndex block of
  Just index -> BlockKeyIndex index
  Nothing -> BlockKeyPosition (contentBlockType block) position

-- | The explicit source index of a block, when its type carries one.
contentBlockIndex :: ContentBlock -> Maybe BlockIndex
contentBlockIndex (TextBlock block) = textBlockIndex block
contentBlockIndex (NonStandardBlock block) = nonStandardBlockIndex block

-- | The protocol type name of a content block.
contentBlockType :: ContentBlock -> Text
contentBlockType (TextBlock _) = "text"
contentBlockType (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue -> maybe "non_standard" id (mapTextField "type" objectValue)
    _ -> "non_standard"

-- | The incremental delta of a block, when it has one.
--
-- A text block yields its text slice, a reasoning block its reasoning, a tool
-- call chunk only its new argument slice, and a block with data its data item.
-- A self-contained block, an empty text or reasoning slice and a block without
-- fresh content yield no delta.
blockDelta :: ContentBlock -> Maybe Delta
blockDelta (TextBlock block)
  | Text.null (textBlockText block) = Nothing
  | otherwise = Just (TextDelta (textBlockText block))
blockDelta (NonStandardBlock block) =
  case nonStandardBlockValue block of
    Object objectValue -> case mapTextField "type" objectValue of
      Just "reasoning" ->
        case mapTextField "reasoning" objectValue of
          Just reasoning
            | not (Text.null reasoning) -> Just (ReasoningDelta reasoning)
          _ -> Nothing
      Just "tool_call_chunk" -> toolCallArgsDelta objectValue
      Just "server_tool_call_chunk" -> toolCallArgsDelta objectValue
      _ -> case KeyMap.lookup "data" objectValue of
        Just value
          | value /= Null -> Just (DataDelta value)
        _ -> Nothing
    _ -> Nothing
  where
    toolCallArgsDelta objectValue = case mapTextField "args" objectValue of
      Just arguments
        | not (Text.null arguments) -> Just (ToolCallArgsDelta arguments)
      _ -> Nothing

-- | Merge the next piece of a block into the accumulated block.
--
-- Text and reasoning append their text; same-type tool call chunks append
-- their argument slices and pick up a late identifier or name; a data slice
-- appends its data. Every other piece replaces the accumulated block, which is
-- the rule for a self-contained block that arrives in its terminal shape.
accumulateBlock :: ContentBlock -> ContentBlock -> ContentBlock
accumulateBlock (TextBlock left) (TextBlock right) =
  TextBlock
    left
      { textBlockText = textBlockText left <> textBlockText right
      , textBlockAnnotations =
          textBlockAnnotations left <> textBlockAnnotations right
      , textBlockId = textBlockId right <|> textBlockId left
      , textBlockExtras =
          Map.union (textBlockExtras right) (textBlockExtras left)
      }
accumulateBlock (NonStandardBlock left) (NonStandardBlock right) =
  NonStandardBlock
    left
      { nonStandardBlockValue =
          accumulateNonStandardValue
            (nonStandardBlockValue left)
            (nonStandardBlockValue right)
      , nonStandardBlockId = nonStandardBlockId right <|> nonStandardBlockId left
      , nonStandardBlockIndex =
          nonStandardBlockIndex left <|> nonStandardBlockIndex right
      }
accumulateBlock _ right = right

-- | Merge two non-standard block values.
accumulateNonStandardValue :: Value -> Value -> Value
accumulateNonStandardValue (Object left) (Object right) =
  Object $ case (mapTextField "type" left, mapTextField "type" right) of
    (Just "reasoning", Just "reasoning") ->
      let merged = KeyMap.union right left
          reasoning =
            textFieldOrEmpty "reasoning" left
              <> textFieldOrEmpty "reasoning" right
      in KeyMap.insert "reasoning" (String reasoning) merged
    (Just "tool_call_chunk", Just "tool_call_chunk") ->
      appendToolCallArguments left right
    (Just "server_tool_call_chunk", Just "server_tool_call_chunk") ->
      appendToolCallArguments left right
    (leftType, rightType)
      | leftType == rightType
          && KeyMap.member "data" right ->
          let merged = KeyMap.union right left
              dataValue =
                case
                  ( KeyMap.lookup "data" left
                  , KeyMap.lookup "data" right
                  )
                of
                  (Just (String leftData), Just (String rightData)) ->
                    String (leftData <> rightData)
                  (_, Just rightData) -> rightData
                  _ -> String Text.empty
          in KeyMap.insert "data" dataValue merged
    _ -> right
accumulateNonStandardValue _ right = right

-- | Append the argument slices of two same-type tool call chunks.
--
-- Only the argument slices accumulate. The identifier and the name are taken
-- from the newer chunk when it carries one, and keep the older value when the
-- newer chunk omits them or sends a JSON null. Every other provider field,
-- such as the extras of a call, keeps its newest non-null value, so it rides
-- on the finish without leaking onto the start or the deltas.
appendToolCallArguments ::
  KeyMap.KeyMap Value ->
  KeyMap.KeyMap Value ->
  KeyMap.KeyMap Value
appendToolCallArguments left right =
  KeyMap.insert "args" (String arguments) merged
  where
    arguments =
      textFieldOrEmpty "args" left <> textFieldOrEmpty "args" right
    merged =
      KeyMap.union
        identity
        ( KeyMap.union
            ( KeyMap.filter
                (/= Null)
                (foldr KeyMap.delete right identityKeys)
            )
            left
        )
    identity =
      KeyMap.fromList
        [ (key, value)
        | key <- identityKeys
        , Just value <- [newestIdentity key]
        , value /= Null
        ]
    identityKeys = [Key.fromText "id", Key.fromText "name"]
    newestIdentity key = case KeyMap.lookup key right of
      Just value | value /= Null -> Just value
      _ -> KeyMap.lookup key left

-- | Read a text field, using the empty text when it is absent.
textFieldOrEmpty :: Text -> KeyMap.KeyMap Value -> Text
textFieldOrEmpty key objectValue =
  maybe Text.empty id (mapTextField key objectValue)

-- | Merge the additional keyword arguments of two chunks.
--
-- A key that appears in both chunks keeps its accumulated value and a nested
-- object is merged field by field, so a provider field that arrives in pieces
-- across chunks survives the assembly. Any other value takes the newer chunk,
-- as a later chunk carries the latest provider state.
mergeMetadata :: Map Text Value -> Map Text Value -> Map Text Value
mergeMetadata = Map.unionWith mergeMetadataValue

-- | Merge two values that share a key in an additional keyword map.
mergeMetadataValue :: Value -> Value -> Value
mergeMetadataValue (Object left) (Object right) =
  Object (KeyMap.unionWith mergeMetadataValue left right)
mergeMetadataValue _ right = right

-- | Sum the usage of two chunks.
accumulateUsage ::
  Maybe UsageMetadata ->
  Maybe UsageMetadata ->
  Maybe UsageMetadata
accumulateUsage Nothing delta = delta
accumulateUsage current Nothing = current
accumulateUsage (Just current) (Just delta) =
  Just
    current
      { usageInputTokens = usageInputTokens current + usageInputTokens delta
      , usageOutputTokens = usageOutputTokens current + usageOutputTokens delta
      , usageTotalTokens = usageTotalTokens current + usageTotalTokens delta
      , usageInputTokenDetails =
          Map.union
            (usageInputTokenDetails delta)
            (usageInputTokenDetails current)
      , usageOutputTokenDetails =
          Map.union
            (usageOutputTokenDetails delta)
            (usageOutputTokenDetails current)
      }

-- | Replace the heavy payload of a block with the skeleton of its start.
--
-- The fields @args@, @data@, @output@, @transcript@ and @value@ are dropped
-- from a self-contained block. An image, audio, video or file block keeps its
-- identifier and MIME type; a non-standard block carries the empty object as
-- its value; a finalized tool call keeps its identifier and name with empty
-- arguments. A text block drops its text, index and annotations while keeping
-- its identifier and small metadata such as @phase@; a reasoning block drops
-- its reasoning and index. The finish event is not affected and still carries
-- the full block.
startSkeleton :: ContentBlock -> ContentBlock
startSkeleton block = case block of
  TextBlock text ->
    TextBlock
      text
        { textBlockText = ""
        , textBlockAnnotations = []
        , textBlockIndex = Nothing
        }
  NonStandardBlock nonStandard ->
    NonStandardBlock
      nonStandard
        { nonStandardBlockValue = skeletonValue (nonStandardBlockValue nonStandard)
        , nonStandardBlockIndex =
            if dropsIndex (nonStandardBlockValue nonStandard)
              then Nothing
              else nonStandardBlockIndex nonStandard
        }

-- | Promote a streamed tool call block to its finalized form.
--
-- A @tool_call_chunk@ or @server_tool_call_chunk@ carries the argument
-- slices accumulated across the chunks of a call. When the block finishes,
-- the accumulated arguments are parsed as JSON: a success becomes a
-- @tool_call@ or a @server_tool_call@, and a failure becomes an
-- @invalid_tool_call@ that keeps the raw argument text and the error
-- @Failed to parse tool call arguments as JSON@. Every block that is not a
-- tool call chunk is returned unchanged, so a text block, a finalized call
-- or a self-contained block passes through.
--
-- A client @tool_call@ drops the provider @index@ so a later chunk cannot be
-- merged into the parsed arguments; a @server_tool_call@ keeps it. The
-- identifier, the name and every other provider field travel onto the
-- finished block, and a missing identifier or name becomes the empty text of
-- the protocol call.
finalizeBlock :: ContentBlock -> ContentBlock
finalizeBlock block@(NonStandardBlock nonStandard) =
  case mapTextValueField "type" objectValue of
    Just "tool_call_chunk" ->
      NonStandardBlock (finalizeToolCallChunk nonStandard True)
    Just "server_tool_call_chunk" ->
      NonStandardBlock (finalizeToolCallChunk nonStandard False)
    _ -> block
  where
    objectValue = nonStandardBlockValue nonStandard
finalizeBlock block = block

-- | Finalize one tool call chunk, client-side or server-side.
--
-- The record keeps the identifier of the block and, for a server call, its
-- provider index; a client call drops the index from the block and its value.
finalizeToolCallChunk :: NonStandardContentBlock -> Bool -> NonStandardContentBlock
finalizeToolCallChunk nonStandard isClient =
  nonStandard
    { nonStandardBlockValue = finalizedValue
    , nonStandardBlockId =
        case mapTextValueField "id" objectValue of
          Just identifier -> Just identifier
          Nothing -> nonStandardBlockId nonStandard
    , nonStandardBlockIndex =
        if isClient then Nothing else nonStandardBlockIndex nonStandard
    }
  where
    objectValue = nonStandardBlockValue nonStandard
    finalizedValue = finalizeToolCallValue objectValue isClient

-- | Finalize the JSON object of a tool call chunk.
finalizeToolCallValue :: Value -> Bool -> Value
finalizeToolCallValue (Object fields) isClient = Object (finalizeToolCallFields fields isClient)
finalizeToolCallValue value _ = value

-- | Build the finalized object of a tool call chunk.
--
-- The chunk-only keys are rewritten, and a parse failure keeps the raw
-- argument text and the parse error. Every other provider field is carried
-- over; the provider @index@ is dropped from a client call only.
finalizeToolCallFields :: KeyMap.KeyMap Value -> Bool -> KeyMap.KeyMap Value
finalizeToolCallFields fields isClient =
  KeyMap.union core extras
  where
    extras =
      KeyMap.filter
        (/= Null)
        (foldr KeyMap.delete fields dropKeys)
    dropKeys =
      if isClient
        then ["type", "id", "name", "args", "index"]
        else ["type", "id", "name", "args"]
    rawArguments = case KeyMap.lookup "args" fields of
      Just (String text) | not (Text.null text) -> text
      _ -> "{}"
    identifier = mapTextField "id" fields
    name = mapTextField "name" fields
    core = case parseArguments rawArguments of
      Just parsed ->
        KeyMap.fromList
          [ ("type", String finalizedType)
          , ("id", String (maybe "" id identifier))
          , ("name", String (maybe "" id name))
          , ("args", parsed)
          ]
      Nothing ->
        KeyMap.fromList $
          [ ("type", String "invalid_tool_call")
          , ("args", String rawArguments)
          , ("error", String "Failed to parse tool call arguments as JSON")
          ]
            <> [("id", String value) | Just value <- [identifier]]
            <> [("name", String value) | Just value <- [name]]
    finalizedType =
      if isClient then "tool_call" else "server_tool_call"

-- | Parse the accumulated arguments of a tool call block as JSON.
parseArguments :: Text -> Maybe Value
parseArguments = decodeStrict' . encodeUtf8

-- | The heavy fields of a block, which a start event never carries.
heavyFields :: [Key.Key]
heavyFields = map Key.fromText ["args", "data", "output", "transcript", "value"]

-- | Build the start value of a block that is carried as a JSON object.
--
-- The deltaable text, reasoning and tool call chunk types replace their
-- incremental field with an empty one; a finalized tool call and a
-- non-standard block restore their required but heavy field with an empty
-- object; every other block only loses the heavy fields.
skeletonValue :: Value -> Value
skeletonValue (Object objectValue) = Object $ case mapTextField "type" objectValue of
  Just "text" ->
    KeyMap.insert "text" (String "") $
      KeyMap.delete "annotations" $
        KeyMap.delete "index" objectValue
  Just "reasoning" ->
    KeyMap.insert "reasoning" (String "") $
      KeyMap.delete "index" objectValue
  Just "tool_call_chunk" ->
    skeletonChunk "tool_call_chunk" objectValue
  Just "server_tool_call_chunk" ->
    skeletonChunk "server_tool_call_chunk" objectValue
  Just "tool_call" ->
    KeyMap.insert "args" (Object KeyMap.empty) (stripHeavy objectValue)
  Just "server_tool_call" ->
    KeyMap.insert "args" (Object KeyMap.empty) (stripHeavy objectValue)
  Just "non_standard" ->
    KeyMap.insert "value" (Object KeyMap.empty) (stripHeavy objectValue)
  _ -> stripHeavy objectValue
skeletonValue value = value

-- | Remove every heavy field from a block object.
stripHeavy :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
stripHeavy objectValue = foldr KeyMap.delete objectValue heavyFields

-- | Build a tool call chunk start from its correlation fields and empty args.
--
-- The Python skeleton constructs a fresh chunk with only the call's type,
-- identifier, name and provider index; provider extras and every argument
-- slice reach consumers on the finish.
skeletonChunk :: Text -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
skeletonChunk blockType objectValue =
  KeyMap.fromList $
    [("type", String blockType), ("args", String "")]
      <> [ (key, value)
         | key <- ["id", "name", "index"]
         , Just value <- [KeyMap.lookup key objectValue]
         ]

-- | Whether the start skeleton of a block drops its index.
dropsIndex :: Value -> Bool
dropsIndex (Object objectValue) =
  case mapTextField "type" objectValue of
    Just "text" -> True
    Just "reasoning" -> True
    _ -> False
dropsIndex _ = False

-- | Read the text value of a JSON field.
mapTextField :: Text -> KeyMap.KeyMap Value -> Maybe Text
mapTextField key objectValue = case KeyMap.lookup (Key.fromText key) objectValue of
  Just (String text) -> Just text
  _ -> Nothing

-- | Read a text field of a JSON value that may not be an object.
mapTextValueField :: Text -> Value -> Maybe Text
mapTextValueField key (Object objectValue) = mapTextField key objectValue
mapTextValueField _ _ = Nothing
