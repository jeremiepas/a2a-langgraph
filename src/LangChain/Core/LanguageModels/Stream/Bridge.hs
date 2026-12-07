-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The compatibility bridge from provider chunks to protocol events.
--
-- This module ports the start skeleton of
-- @libs/core/langchain_core/language_models/_compat_bridge.py@ of
-- @langchain-core@ 1.8.6. A content block start carries the correlation and
-- small metadata of its block, but not its heavy payload: inline media, parsed
-- tool call arguments, arbitrary non-standard values and the other fields that
-- the finish carries in full. The bridge builds a start with 'startSkeleton'
-- and finishes the block with the complete payload.
module LangChain.Core.LanguageModels.Stream.Bridge
  ( startSkeleton
  , finalizeBlock
  ) where

import Data.Aeson (Value (..), decodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.LanguageModels.Stream.Types
  ( ContentBlock (..)
  , NonStandardContentBlock (..)
  , TextContentBlock (..)
  )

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
