-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The foundation shared by the provider content-block translators.
--
-- This module holds the view of a message that a translator reads, the
-- position a chunk occupies in a stream, and the translator type itself. A
-- translation is a pure function of the view, so @Just []@ and 'Nothing' carry
-- the two distinct answers the Python translators distinguish: the message has
-- no blocks, and the translator declines the message so the caller falls back
-- to its own best-effort parse. The module also carries the small readers the
-- provider modules share: the tool-call field readers, the extras population,
-- the non-standard wrapper and the reasoning reader.
--
-- A translator reads the view and never the message records, so the message
-- layer can import the translators without a cyclic import.
module LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  , toolCallName
  , toolCallId
  , toolCallArgs
  , toolCallFragment
  , toolCallIndexOf
  , viewContentText
  , viewContentBlocks
  , populateExtras
  , nonStandardBlock
  , extractReasoningFromAdditionalKwargs
  ) where

import Data.Aeson (Value (..), fromJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Vector (toList)
import LangChain.Core.Messages.Content
  ( BlockIndex (..)
  , ContentBlock (..)
  , NonStandardContentBlock (..)
  )

-- | The position a chunk occupies in the stream of a response.
--
-- The three values the Python @chunk_position@ literal has: a whole message
-- reads no position, and a chunk sits at the first, a middle or the last
-- position of its stream.
data ChunkPosition
  = ChunkPositionFirst
  -- ^ The chunk opens the stream.
  | ChunkPositionMiddle
  -- ^ The chunk sits in the middle of the stream.
  | ChunkPositionLast
  -- ^ The chunk closes the stream.
  deriving stock (Eq, Show)

-- | The view of a message that a provider content-block translator reads.
--
-- The view carries the content and the keyword maps as their Python JSON
-- forms, the tool calls as their Python dictionaries, and the chunk flag and
-- position. A whole message has no chunk position and 'viewIsChunk' of
-- 'False'; a chunk view carries both.
data MessageView = MessageView
  { viewContent :: !Value
  -- ^ The content as a JSON string or a JSON array of blocks.
  , viewToolCalls :: ![Value]
  -- ^ The valid tool calls as their Python dictionaries.
  , viewToolCallChunks :: ![Value]
  -- ^ The tool-call fragments as their Python dictionaries.
  , viewInvalidToolCalls :: ![Value]
  -- ^ The invalid tool calls as their Python dictionaries.
  , viewAdditionalKwargs :: !(Map Text Value)
  -- ^ The provider-specific additional data.
  , viewResponseMetadata :: !(Map Text Value)
  -- ^ The response metadata.
  , viewChunkPosition :: !(Maybe ChunkPosition)
  -- ^ The position of the chunk in its stream; none for a whole message.
  , viewIsChunk :: !Bool
  -- ^ Whether the view came from a chunk.
  }
  deriving stock (Eq, Show)

-- | A provider content-block translator.
--
-- @Just@ carries the translation, including @Just []@ when the translator
-- decided the message has no blocks, and 'Nothing' means the translator
-- declines the message, so the caller falls back to its own best-effort parse.
-- A translator that handles chunks by delegating to the whole-message path
-- gives the same list for both translations, and no built-in translation
-- mutates the view it reads.
data Translator = Translator
  { translateMessage :: MessageView -> Maybe [ContentBlock]
  -- ^ Translate a whole message.
  , translateChunk :: MessageView -> Maybe [ContentBlock]
  -- ^ Translate the content of a chunk.
  }

-- | Read the content of a view as a JSON text, when it carries one.
--
-- A translator whose provider sends a message of plain text reads the text
-- here; a block-list content gives 'Nothing'.
viewContentText :: MessageView -> Maybe Text
viewContentText view = case viewContent view of
  String text -> Just text
  _ -> Nothing

-- | Read the content of a view as the JSON objects of its blocks.
--
-- A block-list content gives one object per block, and a string content gives
-- no objects, because a translator whose provider sends plain text reads the
-- text from 'viewContentText' once instead.
viewContentBlocks :: MessageView -> [Value]
viewContentBlocks view = case viewContent view of
  Array items -> toList items
  _ -> []

-- | Read a text field of a JSON block object.
fieldText :: Text -> Value -> Maybe Text
fieldText key (Object fields) =
  case KeyMap.lookup (Key.fromText key) fields of
    Just (String text) -> Just text
    _ -> Nothing
fieldText _ _ = Nothing

-- | Read the name of a tool-call or fragment JSON object.
toolCallName :: Value -> Maybe Text
toolCallName = fieldText "name"

-- | Read the identifier of a tool-call or fragment JSON object.
--
-- A missing identifier reads as 'Nothing', which is how a streamed fragment
-- arrives, and is the test the shared readers carry.
toolCallId :: Value -> Maybe Text
toolCallId = fieldText "id"

-- | Read the arguments of a tool-call or fragment JSON object.
--
-- The arguments of a tool call are the raw JSON value the provider sent, and
-- a missing field reads as an empty object, so a reader never has to branch on
-- the field.
toolCallArgs :: Value -> Value
toolCallArgs (Object fields) =
  case KeyMap.lookup (Key.fromText "args") fields of
    Just value -> value
    Nothing -> Object KeyMap.empty
toolCallArgs _ = Object KeyMap.empty

-- | Read the streamed arguments of a tool-call fragment as its text.
toolCallFragment :: Value -> Maybe Text
toolCallFragment = fieldText "args"

-- | Read the position a tool-call fragment sits at in its stream.
toolCallIndexOf :: Value -> Maybe BlockIndex
toolCallIndexOf (Object fields) =
  case KeyMap.lookup (Key.fromText "index") fields of
    Just value -> blockIndexFromValue value
    Nothing -> Nothing
toolCallIndexOf _ = Nothing

-- | Read a block index of a JSON number or a JSON string.
blockIndexFromValue :: Value -> Maybe BlockIndex
blockIndexFromValue (String text) = Just (BlockIndexText text)
blockIndexFromValue value@(Number _) =
  case fromJSON value of
    Success intValue -> Just (BlockIndexInt intValue)
    Error _ -> Nothing
blockIndexFromValue _ = Nothing

-- | The unknown fields of a JSON block object, as an extras map.
--
-- Every field whose name is none of the given known fields becomes one entry,
-- including an entry whose value is @null@, because that is what the Python
-- translators write; a converter that drops nulls filters its copy.
populateExtras :: [Text] -> Value -> Map Text Value
populateExtras known (Object fields) =
  Map.filterWithKey
    (\key _ -> not (key `elem` known))
    ( Map.fromList
        [(Key.toText key, value) | (key, value) <- KeyMap.toList fields]
    )
populateExtras _ _ = Map.empty

-- | Wrap a JSON block no translator interpreted in a non-standard block.
--
-- The wrapper is the typed @non_standard@ form whose value is the whole
-- original object, so the source keeps every field it had, and the identifier
-- and index of the source are lifted onto the wrapper without mutating it,
-- which is the Python translation of an unknown block.
nonStandardBlock :: Value -> ContentBlock
nonStandardBlock block =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = block
      , nonStandardBlockId = fieldText "id" block
      , nonStandardBlockIndex = indexField block
      }

-- | Read the index field of a JSON block object.
indexField :: Value -> Maybe BlockIndex
indexField (Object fields) =
  case KeyMap.lookup (Key.fromText "index") fields of
    Just value -> blockIndexFromValue value
    Nothing -> Nothing
indexField _ = Nothing

-- | Extract the reasoning text kept in the additional data.
--
-- The Python translators read @additional_kwargs["reasoning_content"]@, a
-- string that providers such as Ollama, DeepSeek, XAI and Groq set. A missing
-- key or a value that is not text gives 'Nothing'.
extractReasoningFromAdditionalKwargs :: Map Text Value -> Maybe Text
extractReasoningFromAdditionalKwargs additional =
  case Map.lookup "reasoning_content" additional of
    Just (String reasoning) -> Just reasoning
    _ -> Nothing
