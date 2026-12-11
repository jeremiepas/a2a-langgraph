-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The LangChain v0 content-block translator.
--
-- Converts the older LangChain multimodal content, with its @source_type@
-- field, into standard blocks. A v0 @image@, @audio@ or @file@ block carries
-- its data in @url@, @data@ (base64) or @id@ instead of the standard @url@,
-- @base64@ and @file_id@ fields, and a file may carry inline text in @url@.
-- The unknown fields of a v0 block become the extras of the standard block,
-- with the fields whose value is @null@ dropped. A non-standard block is
-- unpacked before conversion, a block whose type is already standard passes
-- through unchanged, and any other block is wrapped as non-standard. The
-- conversion is a pure function of the input, so the source content is never
-- changed.
module LangChain.Core.Messages.Content.LangChainV0
  ( convertV0MultimodalInputToV1
  , convertLegacyV0ContentBlockToV1
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
  ( AudioContentBlock (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , contentBlockFromValue
  )
import LangChain.Core.Messages.Content.Translate (populateExtras)

-- | Convert the older LangChain multimodal blocks of a content list.
--
-- A non-standard block is unpacked before conversion. Its payload of type
-- @image@, @audio@ or @file@ with a @source_type@ is converted to the standard
-- block of its kind; any other payload whose type is one of the fifteen
-- standard kinds passes through unchanged; and anything else is wrapped as a
-- non-standard block, so a provider-specific block survives the conversion.
convertV0MultimodalInputToV1 :: [ContentBlock] -> [ContentBlock]
convertV0MultimodalInputToV1 = map convertBlock
  where
    convertBlock block = case block of
      NonStandardBlock nonStandard ->
        convertUnpacked (nonStandardBlockValue nonStandard)
      _ -> block

    convertUnpacked block = case legacyV0ContentBlock block of
      Just converted -> converted
      Nothing
        | isKnownBlockValue block -> contentBlockFromValue block
        | otherwise -> wrapNonStandard block

-- | Convert one older LangChain multimodal block to a standard block.
--
-- A v0 block is converted with 'legacyV0ContentBlock'; any other value is
-- read with 'contentBlockFromValue', so an already standard block and an
-- unknown provider block keep the reading the message layer gives them.
convertLegacyV0ContentBlockToV1 :: Value -> ContentBlock
convertLegacyV0ContentBlockToV1 block =
  fromMaybe (contentBlockFromValue block) (legacyV0ContentBlock block)

-- | Convert a v0 block when the value is one.
--
-- A block of type @image@, @audio@ or @file@ that carries a @source_type@ is a
-- v0 block. A source type the Python converter does not recognise leaves the
-- value unconverted, which the list conversion then passes through or wraps.
legacyV0ContentBlock :: Value -> Maybe ContentBlock
legacyV0ContentBlock block = do
  kind <- fieldText "type" block
  if kind `elem` ["image", "audio", "file"] && hasKey "source_type" block
    then case kind of
      "image" -> imageBlockFromV0 block
      "audio" -> audioBlockFromV0 block
      _ -> fileBlockFromV0 block
    else Nothing

-- | Convert a v0 image block.
--
-- A URL source becomes @url@, a base64 source becomes @base64@ with its MIME
-- type, and an identifier source becomes @file_id@. The identifier of an
-- @id@ source is the file reference rather than the block identifier, so the
-- block itself carries no identifier.
imageBlockFromV0 :: Value -> Maybe ContentBlock
imageBlockFromV0 block = case sourceTypeOf block of
  Just "url" -> do
    url <- fieldText "url" block
    pure . ImageBlock $
      dataImageBlock
        { imageBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , imageBlockUrl = Just url
        , imageBlockId = fieldText "id" block
        , imageBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "url"] block
        }
  Just "base64" -> do
    base64Data <- fieldText "data" block
    pure . ImageBlock $
      dataImageBlock
        { imageBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , imageBlockBase64 = Just base64Data
        , imageBlockId = fieldText "id" block
        , imageBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "data"] block
        }
  Just "id" -> do
    fileId <- fieldText "id" block
    pure . ImageBlock $
      dataImageBlock
        { imageBlockFileId = Just fileId
        , imageBlockExtras = extrasFor ["type", "source_type", "id"] block
        }
  _ -> Nothing

-- | An image block with no source field set.
dataImageBlock :: ImageContentBlock
dataImageBlock =
  ImageContentBlock
    { imageBlockFileId = Nothing
    , imageBlockMimeType = Nothing
    , imageBlockUrl = Nothing
    , imageBlockBase64 = Nothing
    , imageBlockId = Nothing
    , imageBlockIndex = Nothing
    , imageBlockExtras = Map.empty
    , imageBlockUnknownFields = Map.empty
    }

-- | Convert a v0 audio block.
--
-- A URL source becomes @url@, a base64 source becomes @base64@ with its MIME
-- type, and an identifier source becomes @file_id@.
audioBlockFromV0 :: Value -> Maybe ContentBlock
audioBlockFromV0 block = case sourceTypeOf block of
  Just "url" -> do
    url <- fieldText "url" block
    pure . AudioBlock $
      dataAudioBlock
        { audioBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , audioBlockUrl = Just url
        , audioBlockId = fieldText "id" block
        , audioBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "url"] block
        }
  Just "base64" -> do
    base64Data <- fieldText "data" block
    pure . AudioBlock $
      dataAudioBlock
        { audioBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , audioBlockBase64 = Just base64Data
        , audioBlockId = fieldText "id" block
        , audioBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "data"] block
        }
  Just "id" -> do
    fileId <- fieldText "id" block
    pure . AudioBlock $
      dataAudioBlock
        { audioBlockFileId = Just fileId
        , audioBlockExtras = extrasFor ["type", "source_type", "id"] block
        }
  _ -> Nothing

-- | An audio block with no source field set.
dataAudioBlock :: AudioContentBlock
dataAudioBlock =
  AudioContentBlock
    { audioBlockFileId = Nothing
    , audioBlockMimeType = Nothing
    , audioBlockUrl = Nothing
    , audioBlockBase64 = Nothing
    , audioBlockId = Nothing
    , audioBlockIndex = Nothing
    , audioBlockExtras = Map.empty
    , audioBlockUnknownFields = Map.empty
    }

-- | Convert a v0 file block.
--
-- A URL source becomes @url@, a base64 source becomes @base64@ with its MIME
-- type, an identifier source becomes @file_id@, and a text source becomes a
-- plain-text block whose text is the source URL.
fileBlockFromV0 :: Value -> Maybe ContentBlock
fileBlockFromV0 block = case sourceTypeOf block of
  Just "url" -> do
    url <- fieldText "url" block
    pure . FileBlock $
      dataFileBlock
        { fileBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , fileBlockUrl = Just url
        , fileBlockId = fieldText "id" block
        , fileBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "url"] block
        }
  Just "base64" -> do
    base64Data <- fieldText "data" block
    pure . FileBlock $
      dataFileBlock
        { fileBlockMimeType = nonEmptyText (fieldText "mime_type" block)
        , fileBlockBase64 = Just base64Data
        , fileBlockId = fieldText "id" block
        , fileBlockExtras = extrasFor ["id", "mime_type", "type", "source_type", "data"] block
        }
  Just "id" -> do
    fileId <- fieldText "id" block
    pure . FileBlock $
      dataFileBlock
        { fileBlockFileId = Just fileId
        , fileBlockExtras = extrasFor ["type", "source_type", "id"] block
        }
  Just "text" -> do
    text <- fieldText "url" block
    pure . TextPlainBlock $
      PlainTextContentBlock
        { plainTextBlockText = Just text
        , plainTextBlockTitle = Nothing
        , plainTextBlockContext = Nothing
        , plainTextBlockFileId = Nothing
        , plainTextBlockUrl = Nothing
        , plainTextBlockBase64 = Nothing
        , plainTextBlockId = fieldText "id" block
        , plainTextBlockIndex = Nothing
        , plainTextBlockExtras =
            extrasFor ["id", "mime_type", "type", "source_type", "url"] block
        , plainTextBlockUnknownFields = Map.empty
        }
  _ -> Nothing

-- | A file block with no source field set.
dataFileBlock :: FileContentBlock
dataFileBlock =
  FileContentBlock
    { fileBlockFileId = Nothing
    , fileBlockMimeType = Nothing
    , fileBlockUrl = Nothing
    , fileBlockBase64 = Nothing
    , fileBlockId = Nothing
    , fileBlockIndex = Nothing
    , fileBlockExtras = Map.empty
    , fileBlockUnknownFields = Map.empty
    }

-- | Wrap a block the conversion does not recognise as a non-standard block.
--
-- The wrapper is the typed @non_standard@ form whose value is the whole block,
-- which is what the Python list conversion writes for an unknown kind.
wrapNonStandard :: Value -> ContentBlock
wrapNonStandard block =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = block
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = Nothing
      }

-- | Whether a JSON value names one of the fifteen standard block kinds.
isKnownBlockValue :: Value -> Bool
isKnownBlockValue block =
  case fieldText "type" block of
    Just kind -> kind `elem` knownBlockTypes
    Nothing -> False

-- | The fifteen block kinds of the Python @KNOWN_BLOCK_TYPES@ set.
knownBlockTypes :: [Text]
knownBlockTypes =
  [ "text"
  , "reasoning"
  , "refusal"
  , "tool_call"
  , "invalid_tool_call"
  , "tool_call_chunk"
  , "image"
  , "audio"
  , "file"
  , "text-plain"
  , "video"
  , "server_tool_call"
  , "server_tool_call_chunk"
  , "server_tool_result"
  , "non_standard"
  ]

-- | Read the @source_type@ of a v0 block.
sourceTypeOf :: Value -> Maybe Text
sourceTypeOf = fieldText "source_type"

-- | The unknown fields of a v0 block, without the fields whose value is null.
extrasFor :: [Text] -> Value -> Map Text Value
extrasFor known block =
  Map.filter (not . isNullValue) (populateExtras known block)

-- | Whether a JSON value is @null@.
isNullValue :: Value -> Bool
isNullValue Null = True
isNullValue _ = False

-- | Read a text field of a JSON object.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = case fieldOf key value of
  Just (String text) -> Just text
  _ -> Nothing

-- | Read a member of a JSON object.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Whether a JSON object carries a member.
hasKey :: Text -> Value -> Bool
hasKey key (Object fields) = KeyMap.member (Key.fromText key) fields
hasKey _ _ = False

-- | Keep a text only when it is not empty.
nonEmptyText :: Maybe Text -> Maybe Text
nonEmptyText (Just text)
  | Text.null text = Nothing
nonEmptyText text = text
