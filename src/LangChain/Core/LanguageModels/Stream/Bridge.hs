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
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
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
