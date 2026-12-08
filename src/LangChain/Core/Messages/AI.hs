-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AI message and chunk, tool calls and usage metadata.
--
-- An AI message is a model response. It carries the common fields of
-- 'BaseMessage', the tool calls the model asked for, the calls whose arguments
-- could not be read and optional usage metadata. The chunk variant adds the
-- tool-call fragments a streaming model yields and the position of the chunk in
-- the stream. The constructors complete a plain tool call with its marker,
-- read raw provider calls from @additional_kwargs["tool_calls"]@ and parse a
-- chunk's fragments into tool calls, following the Python @AIMessage@ and
-- @AIMessageChunk@ validators.
module LangChain.Core.Messages.AI
  ( UsageMetadata (..)
  , usageMetadataToJson
  , usageMetadataFromJson
  , addUsage
  , subtractUsage
  , AIMessage (..)
  , AIMessageChunk (..)
  , ChunkPosition (..)
  , aiMessageType
  , aiMessageChunkType
  , newAIMessage
  , newAIMessageChunk
  , addAIMessageChunks
  , aiMessageToJson
  , aiMessageFromJson
  , aiMessageChunkToJson
  , aiMessageChunkFromJson
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode, fromJSON, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import qualified Data.ByteString.Lazy as Lazy
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )
import LangChain.Core.Messages.Base
  ( BaseMessage (..)
  , Content (..)
  , ContentNormalizable (..)
  , MessageError (..)
  , lcAutoPrefix
  , lcIdPrefix
  , mergeContent
  , messageFromJson
  , messageToObject
  )
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
  )
import LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeDicts
  , mergeLists
  )
import LangChain.Core.Messages.Tool
  ( InvalidToolCall (..)
  , ToolCall (..)
  , ToolCallChunk (..)
  , defaultToolParser
  , invalidToolCall
  , invalidToolCallFromJson
  , invalidToolCallToJson
  , toolCallChunk
  , toolCallChunkFromJson
  , toolCallChunkToJson
  , toolCallFromJson
  , toolCallToJson
  , toolCallTypeName
  )
import LangChain.Core.Messages.Usage (dictIntOp)

-- | The token usage of an assistant message.
--
-- The record follows the Python @UsageMetadata@: the input, output and total
-- token counts are required, while the input and output details are maps of
-- provider-specific integer counts. Every detail key is optional and the
-- details need not sum to the full count.
data UsageMetadata = UsageMetadata
  { usageInputTokens :: !Int
  -- ^ The input (or prompt) token count.
  , usageOutputTokens :: !Int
  -- ^ The output (or completion) token count.
  , usageTotalTokens :: !Int
  -- ^ The total token count.
  , usageInputTokenDetails :: !(Map Text Int)
  -- ^ The provider-specific input token counts.
  , usageOutputTokenDetails :: !(Map Text Int)
  -- ^ The provider-specific output token counts.
  , usageTotalCost :: !(Maybe Double)
  -- ^ The optional total cost the provider reports.
  }
  deriving stock (Eq, Show)

-- | An AI message and its tool calls.
--
-- The message is a model response. The tool calls are the valid requests the
-- model made, the invalid calls keep requests whose raw arguments could not be
-- read, and the usage metadata is the optional token count the provider
-- reported.
data AIMessage = AIMessage
  { aiMessageBase :: !BaseMessage
  -- ^ The common fields of the message.
  , aiToolCalls :: ![ToolCall]
  -- ^ The valid tool calls the model asked for.
  , aiInvalidToolCalls :: ![InvalidToolCall]
  -- ^ The tool calls whose arguments could not be read.
  , aiUsageMetadata :: !(Maybe UsageMetadata)
  -- ^ The optional token usage of the response.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of an AI message.
--
-- The embedded message holds the fields that accumulate across the stream, the
-- tool-call chunks hold the fragments of the calls, and the position marks the
-- final chunk of the stream.
data AIMessageChunk = AIMessageChunk
  { aiChunkMessage :: !AIMessage
  -- ^ The AI message the chunk continues.
  , aiChunkToolCallChunks :: ![ToolCallChunk]
  -- ^ The tool-call fragments this chunk carries.
  , aiChunkPosition :: !(Maybe ChunkPosition)
  -- ^ The position of the chunk in the stream, when it is the last one.
  }
  deriving stock (Eq, Show)

-- | The position of a chunk in a streamed message.
--
-- Python only types the final chunk, so the sum has one constructor whose
-- Python text is @last@.
data ChunkPosition
  = ChunkLast
  -- ^ The chunk ends the stream.
  deriving stock (Eq, Ord, Show)

-- | The content normalisation view of the AI message.
instance ContentNormalizable AIMessage where
  normalizableContent = normalizableContent . aiMessageBase
  withNormalizableContent value message =
    message {aiMessageBase = withNormalizableContent value (aiMessageBase message)}
  normalizableResponseMetadata = normalizableResponseMetadata . aiMessageBase
  withNormalizableResponseMetadata metadata message =
    message {aiMessageBase = withNormalizableResponseMetadata metadata (aiMessageBase message)}

-- | The content normalisation view of the AI message chunk.
instance ContentNormalizable AIMessageChunk where
  normalizableContent = normalizableContent . aiChunkMessage
  withNormalizableContent value message =
    message {aiChunkMessage = withNormalizableContent value (aiChunkMessage message)}
  normalizableResponseMetadata = normalizableResponseMetadata . aiChunkMessage
  withNormalizableResponseMetadata metadata message =
    message {aiChunkMessage = withNormalizableResponseMetadata metadata (aiChunkMessage message)}

-- | The serializable declaration of the AI message.
instance LCSerializable AIMessage where
  lcId _ = ["langchain_core", "messages", "ai", "AIMessage"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (aiMessageToJson message)
  lcFromKwargs kwargs =
    case aiMessageFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The serializable declaration of the AI message chunk.
instance LCSerializable AIMessageChunk where
  lcId _ = ["langchain_core", "messages", "ai", "AIMessageChunk"]
  lcIsSerializable _ = True
  lcToKwargs message = lcFieldsFromEnvelope (aiMessageChunkToJson message)
  lcFromKwargs kwargs =
    case aiMessageChunkFromJson (loadedObjectValue kwargs) of
      Right message -> Right message
      Left err -> Left (LCInvalidShape (messageErrorText err))

-- | The Python type name of an AI message.
aiMessageType :: Text
aiMessageType = "ai"

-- | The Python type name of an AI message chunk.
aiMessageChunkType :: Text
aiMessageChunkType = "AIMessageChunk"

-- | Build an AI message, completing and parsing its tool calls.
--
-- Every explicit tool call is completed with the @tool_call@ marker. When no
-- explicit tool call is given, the constructor reads the tool-call blocks of a
-- block content; when neither an explicit tool call nor an invalid call is
-- given, it also reads the raw provider calls under
-- @additional_kwargs["tool_calls"]@, splitting them into valid and invalid
-- calls with 'defaultToolParser'.
newAIMessage ::
  BaseMessage ->
  [ToolCall] ->
  [InvalidToolCall] ->
  Maybe UsageMetadata ->
  AIMessage
newAIMessage base toolCalls invalidCalls usage =
  AIMessage
    { aiMessageBase = base
    , aiToolCalls = calls
    , aiInvalidToolCalls = invalids
    , aiUsageMetadata = usage
    }
  where
    completedCalls = map completeToolCall toolCalls
    blockCalls = map completeToolCall (toolCallsFromContent (messageContent base))
    (rawCalls, rawInvalidCalls) = rawToolCalls base

    calls
      | not (null toolCalls) = completedCalls
      | not (null blockCalls) = blockCalls
      | null invalidCalls = rawCalls
      | otherwise = []

    invalids
      | not (null toolCalls) = invalidCalls
      | not (null blockCalls) = invalidCalls
      | null invalidCalls = rawInvalidCalls
      | otherwise = invalidCalls

-- | Build an AI message chunk, parsing its tool-call fragments.
--
-- When the chunk carries tool-call fragments, every fragment is read as a tool
-- call: a missing or empty argument text becomes an empty object, a parsed
-- object becomes a valid call, and a fragment whose arguments do not read as an
-- object becomes an invalid call. When no fragment is given, the constructor
-- derives the fragments from the embedded message's tool calls, following the
-- Python @init_tool_calls@ validator.
newAIMessageChunk ::
  AIMessage ->
  [ToolCallChunk] ->
  Maybe ChunkPosition ->
  AIMessageChunk
newAIMessageChunk message chunks position =
  case chunks of
    [] ->
      AIMessageChunk
        { aiChunkMessage = message
        , aiChunkToolCallChunks =
            map toolCallToChunk (aiToolCalls message)
              <> map invalidCallToChunk (aiInvalidToolCalls message)
        , aiChunkPosition = position
        }
    _ ->
      let (invalids, calls) = partitionEithers (map parseToolCallChunk chunks)
       in AIMessageChunk
            { aiChunkMessage =
                message
                  { aiToolCalls = calls
                  , aiInvalidToolCalls = invalids
                  }
            , aiChunkToolCallChunks = chunks
            , aiChunkPosition = position
            }

-- | Add AI message chunks into the first one.
--
-- The content, the additional data and the response metadata merge as for any
-- chunk. The tool-call fragments merge with the list rules, so two fragments
-- with the same index join and a fragment without a matching index stays
-- separate; the constructor then parses the merged fragments into tool calls.
-- The usage metadata is the recursive sum of every chunk that has one. The
-- identifier is chosen by preference: a provider-assigned identifier that
-- starts with neither 'lcAutoPrefix' nor 'lcIdPrefix' wins immediately, then an
-- @lc_run-@ identifier, then any other identifier, and an absent identifier
-- loses to a present one. The chunk position is 'ChunkLast' when any chunk
-- carries it, following the Python @add_ai_message_chunks@.
addAIMessageChunks ::
  AIMessageChunk ->
  [AIMessageChunk] ->
  Either MessageError AIMessageChunk
addAIMessageChunks first others = do
  content <- mergeContent (messageContent leftBase) (map chunkContent others)
  additionalKwargs <-
    mergeChunkMaps
      (messageAdditionalKwargs leftBase)
      (map (messageAdditionalKwargs . chunkBase) others)
  responseMetadata <-
    mergeChunkMaps
      (messageResponseMetadata leftBase)
      (map (messageResponseMetadata . chunkBase) others)
  toolCallChunks <- mergeChunkToolCalls (map aiChunkToolCallChunks allChunks)
  let message =
        AIMessage
          { aiMessageBase =
              BaseMessage
                { messageContent = content
                , messageAdditionalKwargs = additionalKwargs
                , messageResponseMetadata = responseMetadata
                , messageName = Nothing
                , messageId = chooseChunkId (map chunkId allChunks)
                }
          , aiToolCalls = []
          , aiInvalidToolCalls = []
          , aiUsageMetadata = sumChunkUsages (map chunkUsage allChunks)
          }
  pure (newAIMessageChunk message toolCallChunks (chunkPosition allChunks))
  where
    allChunks = first : others
    leftBase = aiMessageBase (aiChunkMessage first)
    chunkBase = aiMessageBase . aiChunkMessage
    chunkContent = messageContent . chunkBase
    chunkId = messageId . chunkBase
    chunkUsage = aiUsageMetadata . aiChunkMessage

-- | Merge the tool-call fragments of every chunk with the list rules.
--
-- The fragments are written as their Python JSON objects and merged with
-- 'mergeLists', so fragments sharing an index join and every other fragment is
-- appended. The merged objects are read back as tool-call chunks.
mergeChunkToolCalls :: [[ToolCallChunk]] -> Either MessageError [ToolCallChunk]
mergeChunkToolCalls [] = Right []
mergeChunkToolCalls (firstChunks : restChunks) =
  case
    mergeLists
      (Just (map toolCallChunkToJson firstChunks))
      (map (Just . map toolCallChunkToJson) restChunks)
  of
    Left err -> Left (mergeChunkError err)
    Right Nothing -> Right []
    Right (Just values) -> traverse toolCallChunkFromJson values

-- | Sum every usage metadata a chunk carries.
--
-- When no chunk carries usage metadata the sum is absent; otherwise the present
-- usages are added recursively from a zero usage, which keeps a detail key only
-- one side holds.
sumChunkUsages :: [Maybe UsageMetadata] -> Maybe UsageMetadata
sumChunkUsages usages
  | null present = Nothing
  | otherwise = Just (foldl addNext zeroUsage usages)
  where
    present = [usage | Just usage <- usages]
    addNext accumulated next = addUsage (Just accumulated) next

-- | Choose the identifier of the merged chunk by the three-rank rule.
--
-- A non-empty provider-assigned identifier that starts with neither
-- 'lcAutoPrefix' nor 'lcIdPrefix' wins immediately. Otherwise an @lc_run-@
-- identifier outranks any other identifier and an absent identifier loses to a
-- present one, so the first identifier of the best rank is kept.
chooseChunkId :: [Maybe Text] -> Maybe Text
chooseChunkId = go (-1) Nothing
  where
    go :: Int -> Maybe Text -> [Maybe Text] -> Maybe Text
    go _ best [] = best
    go bestRank best (candidate : rest) =
      case candidate of
        Just identifier
          | Text.null identifier -> go bestRank best rest
          | not (Text.isPrefixOf lcIdPrefix identifier)
          , not (Text.isPrefixOf lcAutoPrefix identifier) ->
              Just identifier
          | otherwise ->
              let rank
                    | Text.isPrefixOf lcIdPrefix identifier = 1
                    | otherwise = 0
               in if rank > bestRank
                    then go rank (Just identifier) rest
                    else go bestRank best rest
        Nothing -> go bestRank best rest

-- | The position of the merged chunk, @last@ when any chunk carries it.
chunkPosition :: [AIMessageChunk] -> Maybe ChunkPosition
chunkPosition chunks
  | any ((== Just ChunkLast) . aiChunkPosition) chunks = Just ChunkLast
  | otherwise = Nothing

-- | Merge two provider-data maps with the dictionary rules.
mergeChunkMaps ::
  Map Text Value ->
  [Map Text Value] ->
  Either MessageError (Map Text Value)
mergeChunkMaps left rights =
  case mergeDicts left rights of
    Left err -> Left (mergeChunkError err)
    Right merged -> Right merged

-- | Recover a message error from a refused merge.
mergeChunkError :: MergeError -> MessageError
mergeChunkError (MergeTypeError text) = MessageError text
mergeChunkError (MergeValueError text) = MessageError text

-- | Write usage metadata in the Python JSON form.
--
-- The writer emits the three required counts and writes each detail object
-- only when its map is non-empty, matching the Python dump of a record whose
-- detail key is absent.
usageMetadataToJson :: UsageMetadata -> Value
usageMetadataToJson usage =
  object
    ( [ "input_tokens" .= usageInputTokens usage
      , "output_tokens" .= usageOutputTokens usage
      , "total_tokens" .= usageTotalTokens usage
      ]
        <> detailField "input_token_details" (usageInputTokenDetails usage)
        <> detailField "output_token_details" (usageOutputTokenDetails usage)
        <> maybe [] (\cost -> ["total_cost" .= cost]) (usageTotalCost usage)
    )

-- | Read usage metadata from the Python JSON form.
--
-- The three counts are required integers. An absent or null detail object
-- reads as an empty map, and every detail value must be an integer, following
-- the Python @int@ annotation of the two detail dictionaries.
usageMetadataFromJson :: Value -> Either MessageError UsageMetadata
usageMetadataFromJson (Object objectValue) = do
  inputTokens <- requiredInt "input_tokens" objectValue
  outputTokens <- requiredInt "output_tokens" objectValue
  totalTokens <- requiredInt "total_tokens" objectValue
  inputDetails <- detailMap "input_token_details" objectValue
  outputDetails <- detailMap "output_token_details" objectValue
  totalCost <- optionalNumber "total_cost" objectValue
  pure
    UsageMetadata
      { usageInputTokens = inputTokens
      , usageOutputTokens = outputTokens
      , usageTotalTokens = totalTokens
      , usageInputTokenDetails = inputDetails
      , usageOutputTokenDetails = outputDetails
      , usageTotalCost = totalCost
      }
usageMetadataFromJson _ =
  Left
    ( MessageError
        "usageMetadataFromJson: expected a JSON object"
    )

-- | Add two optional usage metadata values.
--
-- Two absent usages give zero, one absent usage returns the present one
-- unchanged, and two present usages add the three counts and recursively add
-- every matching integer in their detail objects. A key that only one side
-- holds is kept, following the Python @add_usage@.
addUsage ::
  Maybe UsageMetadata ->
  Maybe UsageMetadata ->
  UsageMetadata
addUsage left right =
  (combineUsage (+) left right)
    { usageTotalCost = combineCost (+) left right
    }

-- | Subtract the right usage metadata from the left.
--
-- The three counts and every matching detail integer use @max(left - right, 0)@,
-- so no count becomes negative. Two absent usages give zero and one absent usage
-- returns the present one unchanged, following the Python @subtract_usage@.
subtractUsage ::
  Maybe UsageMetadata ->
  Maybe UsageMetadata ->
  UsageMetadata
subtractUsage left right =
  (combineUsage (\leftCount rightCount -> max (leftCount - rightCount) 0) left right)
    { usageTotalCost =
        combineCost (\leftCost rightCost -> max (leftCost - rightCost) 0) left right
    }

-- | Combine two optional usages with the given integer operation.
--
-- The operation runs through 'dictIntOp' over the JSON form of the two records,
-- which keeps the detail recursion and the missing-key default in one place.
-- The JSON writer emits a well-formed usage object, so the read back cannot
-- fail; the fallback keeps this function total.
combineUsage ::
  (Int -> Int -> Int) ->
  Maybe UsageMetadata ->
  Maybe UsageMetadata ->
  UsageMetadata
combineUsage _ Nothing Nothing = zeroUsage
combineUsage _ (Just usage) Nothing = usage
combineUsage _ Nothing (Just usage) = usage
combineUsage operation (Just left) (Just right) =
  case
    dictIntOp
      operation
      0
      0
      (stripTotalCost (usageMetadataToJson left))
      (stripTotalCost (usageMetadataToJson right))
  of
    Right value ->
      case usageMetadataFromJson value of
        Right usage -> usage
        Left _ -> zeroUsage
    Left _ -> zeroUsage

-- | Drop the fractional total cost before an integer-only dict operation.
stripTotalCost :: Value -> Value
stripTotalCost (Object objectValue) = Object (KeyMap.delete "total_cost" objectValue)
stripTotalCost value = value

-- | Combine the optional total cost of two usages.
combineCost ::
  (Double -> Double -> Double) ->
  Maybe UsageMetadata ->
  Maybe UsageMetadata ->
  Maybe Double
combineCost _ Nothing Nothing = Nothing
combineCost _ (Just usage) Nothing = usageTotalCost usage
combineCost _ Nothing (Just usage) = usageTotalCost usage
combineCost operation (Just left) (Just right) =
  case (usageTotalCost left, usageTotalCost right) of
    (Nothing, Nothing) -> Nothing
    (Just leftCost, Nothing) -> Just leftCost
    (Nothing, Just rightCost) -> Just rightCost
    (Just leftCost, Just rightCost) -> Just (operation leftCost rightCost)

-- | The zero usage metadata, with no detail keys.
zeroUsage :: UsageMetadata
zeroUsage =
  UsageMetadata
    { usageInputTokens = 0
    , usageOutputTokens = 0
    , usageTotalTokens = 0
    , usageInputTokenDetails = Map.empty
    , usageOutputTokenDetails = Map.empty
    , usageTotalCost = Nothing
    }

-- | Write an AI message as the Python @{type, data}@ envelope.
aiMessageToJson :: AIMessage -> Value
aiMessageToJson = aiMessageEnvelope aiMessageType

-- | Read an AI message from its Python @{type, data}@ envelope.
--
-- The tool calls and invalid calls are read from their arrays, the usage
-- metadata is read when present, and the constructor applies the raw provider
-- call parse when neither call array is given.
aiMessageFromJson :: Value -> Either MessageError AIMessage
aiMessageFromJson value = do
  base <- messageFromJson value
  toolCalls <- readCallsField "tool_calls" toolCallFromJson value
  invalidCalls <- readCallsField "invalid_tool_calls" invalidToolCallFromJson value
  usage <- readUsageField value
  pure (newAIMessage base toolCalls invalidCalls usage)

-- | Write an AI message chunk as the Python @{type, data}@ envelope.
aiMessageChunkToJson :: AIMessageChunk -> Value
aiMessageChunkToJson (AIMessageChunk message chunks position) =
  object
    [ "type" .= aiMessageChunkType
    , "data"
        .= insertFields
          [ ("tool_call_chunks", toJSON (map toolCallChunkToJson chunks))
          , ("chunk_position", maybe Null (String . chunkPositionText) position)
          ]
          (aiMessageDataObject aiMessageChunkType message)
    ]

-- | Read an AI message chunk from its Python @{type, data}@ envelope.
--
-- The embedded AI message is read first, then the tool-call fragments and the
-- chunk position, and the constructor parses the fragments into tool calls.
aiMessageChunkFromJson :: Value -> Either MessageError AIMessageChunk
aiMessageChunkFromJson value = do
  message <- aiMessageFromJson value
  chunks <- readCallsField "tool_call_chunks" toolCallChunkFromJson value
  position <- readChunkPosition value
  pure (newAIMessageChunk message chunks position)

-- | Write an AI message under the given type name as its Python envelope.
aiMessageEnvelope :: Text -> AIMessage -> Value
aiMessageEnvelope messageType message =
  object
    [ "type" .= messageType
    , "data" .= aiMessageDataObject messageType message
    ]

-- | Write the data object of an AI message.
aiMessageDataObject :: Text -> AIMessage -> Value
aiMessageDataObject messageType message =
  insertFields
    [ ( "tool_calls"
      , toJSON (map (toolCallToJson . completeToolCall) (aiToolCalls message))
      )
    , ("invalid_tool_calls", toJSON (map invalidToolCallToJson (aiInvalidToolCalls message)))
    , ( "usage_metadata"
      , maybe Null usageMetadataToJson (aiUsageMetadata message)
      )
    ]
    (messageToObject (aiMessageBase message) messageType)

-- | Complete a plain tool call with the Python type marker.
completeToolCall :: ToolCall -> ToolCall
completeToolCall call = call {toolCallType = Just toolCallTypeName}

-- | Read the tool-call blocks of a block content.
--
-- A non-standard block whose @type@ is @tool_call@ is read as a 'ToolCall'.
-- The other blocks, and a text content, contribute no call.
toolCallsFromContent :: Content -> [ToolCall]
toolCallsFromContent (BlockContent blocks) = mapMaybe blockToolCall blocks
toolCallsFromContent _ = []

-- | Read one content block as a tool call when it is a @tool_call@ block.
blockToolCall :: ContentBlock -> Maybe ToolCall
blockToolCall (NonStandardBlock block) =
  case nonStandardBlockValue block of
    value@(Object fields)
      | lookupType fields == Just "tool_call" ->
          either (const Nothing) Just (toolCallFromJson value)
    _ -> Nothing
blockToolCall _ = Nothing

-- | Read the @type@ field of a JSON object.
lookupType :: KeyMap.KeyMap Value -> Maybe Text
lookupType fields =
  case KeyMap.lookup "type" fields of
    Just (String text) -> Just text
    _ -> Nothing

-- | Parse the raw provider tool calls of the additional data.
rawToolCalls :: BaseMessage -> ([ToolCall], [InvalidToolCall])
rawToolCalls base =
  case Map.lookup "tool_calls" (messageAdditionalKwargs base) of
    Just (Array rawCalls) -> defaultToolParser (toList rawCalls)
    _ -> ([], [])

-- | Parse a JSON text that may still be missing its closing braces, following
-- the Python @parse_partial_json@.
--
-- A text that reads as JSON is returned unchanged. Otherwise the text is
-- rescanned: an unfinished string is closed, raw newlines inside a string are
-- escaped, the missing @}@ and @]@ closers are appended in reverse open order,
-- and the longest prefix that then reads as JSON is returned. A mismatched
-- closing character, or a text with no JSON prefix, is 'Nothing'.
parsePartialJson :: Text -> Maybe Value
parsePartialJson raw =
  case eitherDecodeStrict' (encodeUtf8 raw) of
    Right value -> Just value
    Left _ ->
      case scanPartial (Text.unpack raw) of
        Nothing -> Nothing
        Just (elements, closers) ->
          listToMaybe
            ( mapMaybe
                decodeCandidate
                [ concat (take count elements) <> closers
                | count <- [length elements, length elements - 1 .. 0]
                ]
            )
  where
    decodeCandidate :: String -> Maybe Value
    decodeCandidate candidate =
      case eitherDecodeStrict' (encodeUtf8 (Text.pack candidate)) of
        Right value -> Just value
        Left _ -> Nothing

-- | Scan a text into its normalised characters and the missing closers.
--
-- The characters are split into elements so that a raw newline inside a string
-- becomes the two-character escape @\\n@ and can be removed as one element by
-- the prefix search. The closers are in the order they must be appended.
scanPartial :: String -> Maybe ([String], String)
scanPartial input = do
  (reversed, closers) <- go False False [] [] input
  pure (reverse reversed, closers)
  where
    go :: Bool -> Bool -> [String] -> String -> String -> Maybe ([String], String)
    go inside escaped reversed closers [] =
      let (reversed', closing)
            | inside = (if escaped then drop 1 reversed else reversed, ["\""])
            | otherwise = (reversed, [])
       in Just (closing <> reversed', closers)
    go inside escaped reversed closers (char : rest)
      | inside =
          case char of
            '"'
              | not escaped -> go False False ("\"" : reversed) closers rest
            '\n'
              | not escaped -> go True False ("\\n" : reversed) closers rest
            '\\' -> go True (not escaped) ("\\" : reversed) closers rest
            _ -> go True False ([char] : reversed) closers rest
      | char == '"' = go True False ("\"" : reversed) closers rest
      | char == '{' = go False False ("{" : reversed) ('}' : closers) rest
      | char == '[' = go False False ("[" : reversed) (']' : closers) rest
      | char == '}' || char == ']' =
          case closers of
            (top : remaining)
              | top == char -> go False False ([char] : reversed) remaining rest
            _ -> Nothing
      | otherwise = go False False ([char] : reversed) closers rest

-- | Parse one tool-call fragment into a valid or invalid call.
--
-- A missing or empty argument text becomes an empty object. A text that reads
-- as a JSON object, or that can be completed as partial JSON into an object,
-- becomes a valid call with the chunk's name, identifier and argument object.
-- Any other text, including text that parses to a non-object, becomes an
-- invalid call that keeps the raw argument text and has no error text.
parseToolCallChunk :: ToolCallChunk -> Either InvalidToolCall ToolCall
parseToolCallChunk chunk =
  case toolCallChunkArgs chunk of
    Just rawArguments
      | not (Text.null rawArguments) ->
          case parsePartialJson rawArguments of
            Just arguments@(Object _) ->
              Right
                ToolCall
                  { toolCallId = toolCallChunkId chunk
                  , toolCallName = maybe "" id (toolCallChunkName chunk)
                  , toolCallArgs = arguments
                  , toolCallType = Just toolCallTypeName
                  }
            _ -> Left invalid
    _ ->
      Right
        ToolCall
          { toolCallId = toolCallChunkId chunk
          , toolCallName = maybe "" id (toolCallChunkName chunk)
          , toolCallArgs = Object mempty
          , toolCallType = Just toolCallTypeName
          }
  where
    invalid =
      invalidToolCall
        (toolCallChunkId chunk)
        (toolCallChunkName chunk)
        (toolCallChunkArgs chunk)
        Nothing

-- | Derive a tool-call fragment from a complete tool call.
toolCallToChunk :: ToolCall -> ToolCallChunk
toolCallToChunk call =
  toolCallChunk
    (toolCallId call)
    (Just (toolCallName call))
    (Just (jsonText (toolCallArgs call)))
    Nothing

-- | Derive a tool-call fragment from an invalid tool call.
invalidCallToChunk :: InvalidToolCall -> ToolCallChunk
invalidCallToChunk call =
  toolCallChunk
    (invalidToolCallId call)
    (invalidToolCallName call)
    (invalidToolCallArgs call)
    Nothing

-- | Render a JSON value as compact text.
jsonText :: Value -> Text
jsonText = decodeUtf8 . Lazy.toStrict . encode

-- | Render a chunk position as the Python string.
chunkPositionText :: ChunkPosition -> Text
chunkPositionText ChunkLast = "last"

-- | Insert fields into the data object of an envelope.
insertFields :: [(Key, Value)] -> Value -> Value
insertFields fields (Object objectValue) =
  Object
    ( foldr
        (\(key, fieldValue) accumulated -> KeyMap.insert key fieldValue accumulated)
        objectValue
        fields
    )
insertFields _ value = value

-- | Read an array field and parse each element.
--
-- An absent or null field is the empty list. A field that is not an array is a
-- 'MessageError'.
readCallsField ::
  Key ->
  (Value -> Either MessageError a) ->
  Value ->
  Either MessageError [a]
readCallsField key parse value =
  case dataField key value of
    Nothing -> Right []
    Just Null -> Right []
    Just (Array values) -> traverse parse (toList values)
    Just _ ->
      Left
        ( MessageError
            ( "aiMessageFromJson: the "
                <> Key.toText key
                <> " field is not an array"
            )
        )

-- | Read the optional usage metadata field.
readUsageField :: Value -> Either MessageError (Maybe UsageMetadata)
readUsageField value =
  case dataField "usage_metadata" value of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just usage -> Just <$> usageMetadataFromJson usage

-- | Read the optional chunk position field.
readChunkPosition :: Value -> Either MessageError (Maybe ChunkPosition)
readChunkPosition value =
  case dataField "chunk_position" value of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just (String "last") -> Right (Just ChunkLast)
    Just (String other) ->
      Left
        ( MessageError
            ( "aiMessageChunkFromJson: unexpected chunk position "
                <> other
            )
        )
    Just _ ->
      Left
        ( MessageError
            "aiMessageChunkFromJson: the chunk_position field is not text"
        )

-- | Read a field from the data object of an envelope or from a bare data object.
dataField :: Key -> Value -> Maybe Value
dataField key (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just (Object dataObject) -> KeyMap.lookup key dataObject
    _ -> KeyMap.lookup key envelope
dataField _ _ = Nothing

-- | Write a non-empty detail map under its Python key.
detailField :: Key -> Map Text Int -> [Pair]
detailField key details
  | Map.null details = []
  | otherwise = [key .= details]

-- | Read an optional detail object into an integer map.
--
-- An absent or null field is the empty map. A field that is not an object, or
-- an object with a non-integer value, is a 'MessageError'.
detailMap :: Key -> KeyMap.KeyMap Value -> Either MessageError (Map Text Int)
detailMap key objectValue =
  case KeyMap.lookup key objectValue of
    Nothing -> Right Map.empty
    Just Null -> Right Map.empty
    Just (Object details) ->
      Map.fromList <$> traverse readDetail (KeyMap.toList details)
    Just _ ->
      Left
        ( MessageError
            ( "usageMetadataFromJson: the "
                <> Key.toText key
                <> " field is not an object"
            )
        )
  where
    readDetail (name, value) = do
      count <-
        case fromJSON value of
          Success intValue -> Right intValue
          Error _ ->
            Left
              ( MessageError
                  ( "usageMetadataFromJson: the "
                      <> Key.toText key
                      <> " field holds a non-integer value"
                  )
              )
      pure (Key.toText name, count)

-- | Read a required integer field.
requiredInt :: Key -> KeyMap.KeyMap Value -> Either MessageError Int
requiredInt key objectValue =
  case KeyMap.lookup key objectValue of
    Just value ->
      case fromJSON value of
        Success intValue -> Right intValue
        Error _ ->
          Left
            ( MessageError
                ( "usageMetadataFromJson: the "
                    <> Key.toText key
                    <> " field is missing or not an integer"
                )
            )
    Nothing ->
      Left
        ( MessageError
            ( "usageMetadataFromJson: the "
                <> Key.toText key
                <> " field is missing or not an integer"
            )
        )

-- | Read an optional numeric field.
optionalNumber :: Key -> KeyMap.KeyMap Value -> Either MessageError (Maybe Double)
optionalNumber key objectValue =
  case KeyMap.lookup key objectValue of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just (Number value) -> Right (Just (toRealFloat value))
    Just _ ->
      Left
        ( MessageError
            ( "usageMetadataFromJson: the "
                <> Key.toText key
                <> " field is not a number"
            )
        )
