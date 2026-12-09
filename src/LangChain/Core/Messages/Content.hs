-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The content blocks of a message and their JSON form.
--
-- The message layer stores content as a text or an ordered list of blocks. This
-- module supplies the block sum, the per-kind records of the fifteen block kinds
-- the Python layer knows, and the readers and writers that
-- 'LangChain.Core.Messages.Base' wraps. A JSON object whose @type@ is not one of
-- the known kinds is kept as a non-standard block so it survives a round trip,
-- and the provider translators extend the standard blocks with the arms they use.
-- Every arm keeps the flat fields it does not interpret, as a Python block dict
-- does, so a round trip preserves the legacy and provider spellings.
module LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ToolCallContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , InvalidToolCallContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolCallChunkContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , ImageContentBlock (..)
  , AudioContentBlock (..)
  , VideoContentBlock (..)
  , FileContentBlock (..)
  , PlainTextContentBlock (..)
  , NonStandardContentBlock (..)
  , Annotation (..)
  , Citation (..)
  , NonStandardAnnotation (..)
  , BlockIndex (..)
  , ContentError (..)
  , CreateOptions (..)
  , defaultCreateOptions
  , contentAutoId
  , createTextBlock
  , createReasoningBlock
  , createToolCallBlock
  , createCitation
  , createNonStandardBlock
  , createImageBlock
  , createAudioBlock
  , createVideoBlock
  , createFileBlock
  , createPlainTextBlock
  , isDataContentBlock
  , isDataBlock
  , contentBlockFromValue
  , contentBlockToValue
  , blocksFromValue
  , blocksToValue
  ) where

import Data.Aeson (Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Pair, Result (..))
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified Data.Vector as Vector

-- | One block of a message content.
--
-- A block is a text block, one of the per-kind blocks of the Python layer, or a
-- non-standard block that the message layer keeps as data. The provider
-- translators read a 'ContentBlock' and map it to the JSON their API expects.
data ContentBlock
  = TextBlock !TextContentBlock
  -- ^ A text block.
  | ReasoningBlock !ReasoningContentBlock
  -- ^ A block holding the reasoning the model produced before its answer.
  | RefusalBlock !RefusalContentBlock
  -- ^ A block holding an explicit refusal reported by the provider.
  | ToolCallBlock !ToolCallContentBlock
  -- ^ A model's request to call a tool.
  | ToolCallChunkBlock !ToolCallChunkContentBlock
  -- ^ A streamed fragment of a tool call.
  | InvalidToolCallBlock !InvalidToolCallContentBlock
  -- ^ A tool call that could not be parsed.
  | ServerToolCallBlock !ServerToolCallContentBlock
  -- ^ A tool call the provider runs itself.
  | ServerToolCallChunkBlock !ServerToolCallChunkContentBlock
  -- ^ A streamed fragment of a server-side tool call.
  | ServerToolResultBlock !ServerToolResultContentBlock
  -- ^ The result of a server-side tool call.
  | ImageBlock !ImageContentBlock
  -- ^ An image block.
  | AudioBlock !AudioContentBlock
  -- ^ An audio block.
  | FileBlock !FileContentBlock
  -- ^ A file block that is not an image, an audio or a plain text.
  | TextPlainBlock !PlainTextContentBlock
  -- ^ A plain-text document block.
  | VideoBlock !VideoContentBlock
  -- ^ A video block.
  | NonStandardBlock !NonStandardContentBlock
  -- ^ A block the message layer does not interpret.
  deriving stock (Eq, Show)

-- | A text output of a message.
data TextContentBlock = TextContentBlock
  { textBlockText :: !Text
  -- ^ The text of the block.
  , textBlockAnnotations :: ![Annotation]
  -- ^ The citations and other annotations attached to the text.
  , textBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , textBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , textBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the text.
  }
  deriving stock (Eq, Show)

-- | The reasoning a model produced before its answer.
data ReasoningContentBlock = ReasoningContentBlock
  { reasoningBlockReasoning :: !(Maybe Text)
  -- ^ The reasoning text; a provider may redact it and keep it in the extras.
  , reasoningBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , reasoningBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , reasoningBlockExtras :: !(Map Text Value)
  -- ^ The extra fields, for example a redaction marker.
  , reasoningBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | An explicit refusal reported by the provider.
data RefusalContentBlock = RefusalContentBlock
  { refusalBlockRefusal :: !Text
  -- ^ The refusal text, which may be empty.
  , refusalBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , refusalBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , refusalBlockExtras :: !(Map Text Value)
  -- ^ The extra fields, for example a refusal category.
  , refusalBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | The arguments of a tool call or a server-side tool call.
--
-- The arguments are written back as they were read, so an unusable argument
-- text reaches the tool layer the way the Python layer keeps it.
data ToolCallContentBlock = ToolCallContentBlock
  { toolCallBlockId :: !(Maybe Text)
  -- ^ The identifier that pairs the call with its result; it may be absent.
  , toolCallBlockName :: !Text
  -- ^ The name of the tool to call.
  , toolCallBlockArgs :: !Value
  -- ^ The arguments of the call, written back as they were read.
  , toolCallBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , toolCallBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the call.
  , toolCallBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a tool call.
data ToolCallChunkContentBlock = ToolCallChunkContentBlock
  { toolCallChunkBlockId :: !(Maybe Text)
  -- ^ The identifier of the call the fragment belongs to; it may be absent.
  , toolCallChunkBlockName :: !(Maybe Text)
  -- ^ The name of the tool fragment; it may be absent.
  , toolCallChunkBlockArgs :: !(Maybe Text)
  -- ^ The fragment of the JSON arguments; it may be absent.
  , toolCallChunkBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , toolCallChunkBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the fragment.
  , toolCallChunkBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A tool call that could not be parsed.
data InvalidToolCallContentBlock = InvalidToolCallContentBlock
  { invalidToolCallBlockId :: !(Maybe Text)
  -- ^ The identifier of the call; it may be absent.
  , invalidToolCallBlockName :: !(Maybe Text)
  -- ^ The name of the tool; it may be absent.
  , invalidToolCallBlockArgs :: !(Maybe Text)
  -- ^ The unusable argument text; it may be absent.
  , invalidToolCallBlockError :: !(Maybe Text)
  -- ^ The parse error text; it may be absent.
  , invalidToolCallBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , invalidToolCallBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the call.
  , invalidToolCallBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A tool call that the provider runs itself, for example a web search.
data ServerToolCallContentBlock = ServerToolCallContentBlock
  { serverToolCallBlockId :: !Text
  -- ^ The identifier of the call.
  , serverToolCallBlockName :: !Text
  -- ^ The name of the tool the provider runs.
  , serverToolCallBlockArgs :: !Value
  -- ^ The arguments of the call, written back as they were read.
  , serverToolCallBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , serverToolCallBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the call.
  , serverToolCallBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A streamed fragment of a server-side tool call.
data ServerToolCallChunkContentBlock = ServerToolCallChunkContentBlock
  { serverToolCallChunkBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the call the fragment belongs to.
  , serverToolCallChunkBlockName :: !(Maybe Text)
  -- ^ The optional name of the tool fragment.
  , serverToolCallChunkBlockArgs :: !(Maybe Text)
  -- ^ The optional fragment of the JSON arguments.
  , serverToolCallChunkBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , serverToolCallChunkBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the fragment.
  , serverToolCallChunkBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | How a server-side tool call ended.
data ServerToolStatus
  = ServerToolStatusSuccess
  -- ^ The tool ran to completion.
  | ServerToolStatusError
  -- ^ The tool failed.
  deriving stock (Eq, Ord, Show)

-- | The result of a server-side tool call.
data ServerToolResultContentBlock = ServerToolResultContentBlock
  { serverToolResultBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the result.
  , serverToolResultBlockToolCallId :: !Text
  -- ^ The identifier of the call the result belongs to.
  , serverToolResultBlockStatus :: !ServerToolStatus
  -- ^ Whether the call succeeded or failed.
  , serverToolResultBlockOutput :: !(Maybe Value)
  -- ^ The JSON output of the call.
  , serverToolResultBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , serverToolResultBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the result.
  , serverToolResultBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | An image of a message.
data ImageContentBlock = ImageContentBlock
  { imageBlockFileId :: !(Maybe Text)
  -- ^ The reference to the image in an external file storage.
  , imageBlockMimeType :: !(Maybe Text)
  -- ^ The MIME type of the image.
  , imageBlockUrl :: !(Maybe Text)
  -- ^ The URL of the image.
  , imageBlockBase64 :: !(Maybe Text)
  -- ^ The image data as a base64 string.
  , imageBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , imageBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , imageBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the image.
  , imageBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, for example the legacy
  -- @source_type@ and @data@ spellings, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | An audio of a message.
data AudioContentBlock = AudioContentBlock
  { audioBlockFileId :: !(Maybe Text)
  -- ^ The reference to the audio in an external file storage.
  , audioBlockMimeType :: !(Maybe Text)
  -- ^ The MIME type of the audio.
  , audioBlockUrl :: !(Maybe Text)
  -- ^ The URL of the audio.
  , audioBlockBase64 :: !(Maybe Text)
  -- ^ The audio data as a base64 string.
  , audioBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , audioBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , audioBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the audio.
  , audioBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, for example the legacy
  -- @source_type@ and @data@ spellings, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A video of a message.
data VideoContentBlock = VideoContentBlock
  { videoBlockFileId :: !(Maybe Text)
  -- ^ The reference to the video in an external file storage.
  , videoBlockMimeType :: !(Maybe Text)
  -- ^ The MIME type of the video.
  , videoBlockUrl :: !(Maybe Text)
  -- ^ The URL of the video.
  , videoBlockBase64 :: !(Maybe Text)
  -- ^ The video data as a base64 string.
  , videoBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , videoBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , videoBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the video.
  , videoBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, for example the legacy
  -- @source_type@ and @data@ spellings, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A file that is not an image, an audio or a plain text.
data FileContentBlock = FileContentBlock
  { fileBlockFileId :: !(Maybe Text)
  -- ^ The reference to the file in an external file storage.
  , fileBlockMimeType :: !(Maybe Text)
  -- ^ The MIME type of the file.
  , fileBlockUrl :: !(Maybe Text)
  -- ^ The URL of the file.
  , fileBlockBase64 :: !(Maybe Text)
  -- ^ The file data as a base64 string.
  , fileBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , fileBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , fileBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the file.
  , fileBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, for example the legacy
  -- @source_type@ and @data@ spellings, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | A plain-text document, for example a text or a markdown file.
data PlainTextContentBlock = PlainTextContentBlock
  { plainTextBlockText :: !(Maybe Text)
  -- ^ The text of the document; it is optional when the data is base64.
  , plainTextBlockTitle :: !(Maybe Text)
  -- ^ The title of the document.
  , plainTextBlockContext :: !(Maybe Text)
  -- ^ Context about the document, for example a summary.
  , plainTextBlockFileId :: !(Maybe Text)
  -- ^ The reference to the document in an external file storage.
  , plainTextBlockUrl :: !(Maybe Text)
  -- ^ The URL of the document.
  , plainTextBlockBase64 :: !(Maybe Text)
  -- ^ The document data as a base64 string.
  , plainTextBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , plainTextBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , plainTextBlockExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the document.
  , plainTextBlockUnknownFields :: !(Map Text Value)
  -- ^ The flat fields the arm does not interpret, for example the legacy
  -- @source_type@ spellings, kept for a round trip.
  }
  deriving stock (Eq, Show)

-- | Content the message layer does not interpret.
--
-- The flag 'nonStandardBlockTyped' tells the two forms apart: a typed
-- @non_standard@ block whose @value@ object is the payload, and an unknown
-- provider object whose whole JSON is the value, so both survive a round trip.
-- Provider-specific data belongs in 'nonStandardBlockValue', not in a separate
-- extra field.
data NonStandardContentBlock = NonStandardContentBlock
  { nonStandardBlockTyped :: !Bool
  -- ^ Whether the block carries the typed @non_standard@ form rather than an
  -- unknown provider object.
  , nonStandardBlockValue :: !Value
  -- ^ The provider data; the whole JSON object for an unknown kind.
  , nonStandardBlockId :: !(Maybe Text)
  -- ^ The optional identifier of the block.
  , nonStandardBlockIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  }
  deriving stock (Eq, Show)

-- | An annotation attached to a text block.
data Annotation
  = CitationAnnotation !Citation
  -- ^ A citation of source material.
  | NonStandardAnnotation !NonStandardAnnotation
  -- ^ An annotation the message layer does not interpret.
  deriving stock (Eq, Show)

-- | A citation of source material in a text block.
data Citation = Citation
  { citationId :: !(Maybe Text)
  -- ^ The optional identifier of the citation.
  , citationUrl :: !(Maybe Text)
  -- ^ The URL of the source.
  , citationTitle :: !(Maybe Text)
  -- ^ The title of the source.
  , citationStartIndex :: !(Maybe Int)
  -- ^ The start offset of the cited text in the response.
  , citationEndIndex :: !(Maybe Int)
  -- ^ The end offset of the cited text in the response.
  , citationCitedText :: !(Maybe Text)
  -- ^ The text the citation names.
  , citationExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the citation.
  }
  deriving stock (Eq, Show)

-- | An annotation the message layer does not interpret.
data NonStandardAnnotation = NonStandardAnnotationData
  { nonStandardAnnotationId :: !(Maybe Text)
  -- ^ The optional identifier of the annotation.
  , nonStandardAnnotationValue :: !Value
  -- ^ The whole JSON object of the annotation.
  }
  deriving stock (Eq, Show)

-- | The position of a block in a streamed list.
--
-- Python types an index as an integer or a string, and the translators mint
-- strings such as @lc_rs_305f30@ to keep streamed blocks apart.
data BlockIndex
  = BlockIndexInt !Int
  -- ^ An integer position.
  | BlockIndexText !Text
  -- ^ A text position.
  deriving stock (Eq, Ord, Show)

-- | Read a JSON value as a content block.
--
-- A bare string becomes a text block. An object whose @type@ names one of the
-- known kinds becomes the block of that kind; every other object and every other
-- value becomes a non-standard block, so an unknown provider block survives a
-- round trip.
contentBlockFromValue :: Value -> ContentBlock
contentBlockFromValue value@(Object objectValue) =
  case lookupText "type" objectValue of
    Just kind -> readKnownBlock kind objectValue value
    Nothing -> passthrough value objectValue
contentBlockFromValue (String text) =
  TextBlock (TextContentBlock text [] Nothing Nothing Map.empty)
contentBlockFromValue value =
  passthrough value KeyMap.empty

-- | Read one of the known block kinds.
readKnownBlock :: Text -> KeyMap.KeyMap Value -> Value -> ContentBlock
readKnownBlock kind objectValue value
  | kind == "text", Just (String text) <- KeyMap.lookup "text" objectValue =
      TextBlock
        TextContentBlock
          { textBlockText = text
          , textBlockAnnotations =
              annotationsFromValue (KeyMap.lookup "annotations" objectValue)
          , textBlockId = lookupText "id" objectValue
          , textBlockIndex = lookupIndex objectValue
          , textBlockExtras = lookupExtras objectValue
          }
  | kind == "reasoning" =
      ReasoningBlock
        ReasoningContentBlock
          { reasoningBlockReasoning = lookupText "reasoning" objectValue
          , reasoningBlockId = lookupText "id" objectValue
          , reasoningBlockIndex = lookupIndex objectValue
          , reasoningBlockExtras = lookupExtras objectValue
          , reasoningBlockUnknownFields =
              blockUnknownFields ["type", "id", "index", "extras", "reasoning"] objectValue
          }
  | kind == "refusal" =
      RefusalBlock
        RefusalContentBlock
          { refusalBlockRefusal = maybe "" id (lookupText "refusal" objectValue)
          , refusalBlockId = lookupText "id" objectValue
          , refusalBlockIndex = lookupIndex objectValue
          , refusalBlockExtras = lookupExtras objectValue
          , refusalBlockUnknownFields =
              blockUnknownFields ["type", "id", "index", "extras", "refusal"] objectValue
          }
  | kind == "tool_call" =
      ToolCallBlock
        ToolCallContentBlock
          { toolCallBlockId = lookupText "id" objectValue
          , toolCallBlockName = maybe "" id (lookupText "name" objectValue)
          , toolCallBlockArgs = fromMaybe emptyObject (lookupMember "args" objectValue)
          , toolCallBlockIndex = lookupIndex objectValue
          , toolCallBlockExtras = lookupExtras objectValue
          , toolCallBlockUnknownFields =
              blockUnknownFields ["type", "id", "name", "args", "index", "extras"] objectValue
          }
  | kind == "tool_call_chunk" =
      ToolCallChunkBlock
        ToolCallChunkContentBlock
          { toolCallChunkBlockId = lookupText "id" objectValue
          , toolCallChunkBlockName = lookupText "name" objectValue
          , toolCallChunkBlockArgs = lookupText "args" objectValue
          , toolCallChunkBlockIndex = lookupIndex objectValue
          , toolCallChunkBlockExtras = lookupExtras objectValue
          , toolCallChunkBlockUnknownFields =
              blockUnknownFields ["type", "id", "name", "args", "index", "extras"] objectValue
          }
  | kind == "invalid_tool_call" =
      InvalidToolCallBlock
        InvalidToolCallContentBlock
          { invalidToolCallBlockId = lookupText "id" objectValue
          , invalidToolCallBlockName = lookupText "name" objectValue
          , invalidToolCallBlockArgs = lookupText "args" objectValue
          , invalidToolCallBlockError = lookupText "error" objectValue
          , invalidToolCallBlockIndex = lookupIndex objectValue
          , invalidToolCallBlockExtras = lookupExtras objectValue
          , invalidToolCallBlockUnknownFields =
              blockUnknownFields
                ["type", "id", "name", "args", "error", "index", "extras"]
                objectValue
          }
  | kind == "server_tool_call" =
      ServerToolCallBlock
        ServerToolCallContentBlock
          { serverToolCallBlockId = maybe "" id (lookupText "id" objectValue)
          , serverToolCallBlockName = maybe "" id (lookupText "name" objectValue)
          , serverToolCallBlockArgs = fromMaybe emptyObject (lookupMember "args" objectValue)
          , serverToolCallBlockIndex = lookupIndex objectValue
          , serverToolCallBlockExtras = lookupExtras objectValue
          , serverToolCallBlockUnknownFields =
              blockUnknownFields ["type", "id", "name", "args", "index", "extras"] objectValue
          }
  | kind == "server_tool_call_chunk" =
      ServerToolCallChunkBlock
        ServerToolCallChunkContentBlock
          { serverToolCallChunkBlockId = lookupText "id" objectValue
          , serverToolCallChunkBlockName = lookupText "name" objectValue
          , serverToolCallChunkBlockArgs = lookupText "args" objectValue
          , serverToolCallChunkBlockIndex = lookupIndex objectValue
          , serverToolCallChunkBlockExtras = lookupExtras objectValue
          , serverToolCallChunkBlockUnknownFields =
              blockUnknownFields ["type", "id", "name", "args", "index", "extras"] objectValue
          }
  | kind == "server_tool_result" =
      ServerToolResultBlock
        ServerToolResultContentBlock
          { serverToolResultBlockId = lookupText "id" objectValue
          , serverToolResultBlockToolCallId =
              maybe "" id (lookupText "tool_call_id" objectValue)
          , serverToolResultBlockStatus = serverToolStatusFromValue objectValue
          , serverToolResultBlockOutput = lookupMember "output" objectValue
          , serverToolResultBlockIndex = lookupIndex objectValue
          , serverToolResultBlockExtras = lookupExtras objectValue
          , serverToolResultBlockUnknownFields =
              blockUnknownFields
                ["type", "id", "tool_call_id", "status", "output", "index", "extras"]
                objectValue
          }
  | kind == "image" || kind == "audio" || kind == "video" || kind == "file" =
      readDataBlock kind objectValue
  | kind == "text-plain" =
      TextPlainBlock
        PlainTextContentBlock
          { plainTextBlockText = lookupText "text" objectValue
          , plainTextBlockTitle = lookupText "title" objectValue
          , plainTextBlockContext = lookupText "context" objectValue
          , plainTextBlockFileId = lookupText "file_id" objectValue
          , plainTextBlockUrl = lookupText "url" objectValue
          , plainTextBlockBase64 = lookupText "base64" objectValue
          , plainTextBlockId = lookupText "id" objectValue
          , plainTextBlockIndex = lookupIndex objectValue
          , plainTextBlockExtras = lookupExtras objectValue
          , plainTextBlockUnknownFields =
              blockUnknownFields
                ["type", "id", "index", "extras", "text", "title", "context", "mime_type", "file_id", "url", "base64"]
                objectValue
          }
  | kind == "non_standard" =
      NonStandardBlock
        NonStandardContentBlock
          { nonStandardBlockTyped = True
          , nonStandardBlockValue = lookupObjectValue "value" objectValue
          , nonStandardBlockId = lookupText "id" objectValue
          , nonStandardBlockIndex = lookupIndex objectValue
          }
  | otherwise = passthrough value objectValue

-- | Read a data block of an image, an audio, a video or a file.
readDataBlock :: Text -> KeyMap.KeyMap Value -> ContentBlock
readDataBlock kind objectValue =
  let fields = dataFields objectValue
      identifier = lookupText "id" objectValue
      index = lookupIndex objectValue
      extras = lookupExtras objectValue
      unknowns =
        blockUnknownFields
          ["type", "id", "index", "extras", "file_id", "mime_type", "url", "base64"]
          objectValue
   in case kind of
        "image" ->
          ImageBlock
            ImageContentBlock
              { imageBlockFileId = dataFieldFileId fields
              , imageBlockMimeType = dataFieldMimeType fields
              , imageBlockUrl = dataFieldUrl fields
              , imageBlockBase64 = dataFieldBase64 fields
              , imageBlockId = identifier
              , imageBlockIndex = index
              , imageBlockExtras = extras
              , imageBlockUnknownFields = unknowns
              }
        "audio" ->
          AudioBlock
            AudioContentBlock
              { audioBlockFileId = dataFieldFileId fields
              , audioBlockMimeType = dataFieldMimeType fields
              , audioBlockUrl = dataFieldUrl fields
              , audioBlockBase64 = dataFieldBase64 fields
              , audioBlockId = identifier
              , audioBlockIndex = index
              , audioBlockExtras = extras
              , audioBlockUnknownFields = unknowns
              }
        "video" ->
          VideoBlock
            VideoContentBlock
              { videoBlockFileId = dataFieldFileId fields
              , videoBlockMimeType = dataFieldMimeType fields
              , videoBlockUrl = dataFieldUrl fields
              , videoBlockBase64 = dataFieldBase64 fields
              , videoBlockId = identifier
              , videoBlockIndex = index
              , videoBlockExtras = extras
              , videoBlockUnknownFields = unknowns
              }
        _ ->
          FileBlock
            FileContentBlock
              { fileBlockFileId = dataFieldFileId fields
              , fileBlockMimeType = dataFieldMimeType fields
              , fileBlockUrl = dataFieldUrl fields
              , fileBlockBase64 = dataFieldBase64 fields
              , fileBlockId = identifier
              , fileBlockIndex = index
              , fileBlockExtras = extras
              , fileBlockUnknownFields = unknowns
              }

-- | The source fields that an image, an audio, a video and a file share.
data DataFields = DataFields
  { dataFieldFileId :: !(Maybe Text)
  -- ^ The reference to the data in an external file storage.
  , dataFieldMimeType :: !(Maybe Text)
  -- ^ The MIME type of the data.
  , dataFieldUrl :: !(Maybe Text)
  -- ^ The URL of the data.
  , dataFieldBase64 :: !(Maybe Text)
  -- ^ The data as a base64 string.
  }

-- | Read the shared source fields of a data block.
dataFields :: KeyMap.KeyMap Value -> DataFields
dataFields objectValue =
  DataFields
    { dataFieldFileId = lookupText "file_id" objectValue
    , dataFieldMimeType = lookupText "mime_type" objectValue
    , dataFieldUrl = lookupText "url" objectValue
    , dataFieldBase64 = lookupText "base64" objectValue
    }

-- | Keep a value the message layer does not interpret as a non-standard block.
--
-- For an object, the identifier and the index of the object are also read, so a
-- round trip writes them back where they were found.
passthrough :: Value -> KeyMap.KeyMap Value -> ContentBlock
passthrough value objectValue =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = False
      , nonStandardBlockValue = value
      , nonStandardBlockId = lookupText "id" objectValue
      , nonStandardBlockIndex = lookupIndex objectValue
      }

-- | Read the status of a server tool result.
serverToolStatusFromValue :: KeyMap.KeyMap Value -> ServerToolStatus
serverToolStatusFromValue objectValue =
  case lookupText "status" objectValue of
    Just "error" -> ServerToolStatusError
    _ -> ServerToolStatusSuccess

-- | Write a server tool status as its Python JSON text.
serverToolStatusToValue :: ServerToolStatus -> Text
serverToolStatusToValue ServerToolStatusSuccess = "success"
serverToolStatusToValue ServerToolStatusError = "error"

-- | Write a content block in its Python JSON form.
--
-- A block writes its @type@, the fields its kind requires, the optional fields
-- that are present, the shared identifier, index and extras, and the flat fields
-- it does not interpret. A non-standard block without the typed form is written
-- back as the value it held.
contentBlockToValue :: ContentBlock -> Value
contentBlockToValue (TextBlock block) =
  object
    ( [ "type" .= ("text" :: Text)
      , "text" .= textBlockText block
      ]
        <> optionalAnnotations (textBlockAnnotations block)
        <> blockMetadata (textBlockId block) (textBlockIndex block) (textBlockExtras block)
    )
contentBlockToValue (ReasoningBlock block) =
  object
    ( ["type" .= ("reasoning" :: Text)]
        <> optionalText "reasoning" (reasoningBlockReasoning block)
        <> blockMetadata (reasoningBlockId block) (reasoningBlockIndex block) (reasoningBlockExtras block)
        <> unknownFieldPairs (reasoningBlockUnknownFields block)
    )
contentBlockToValue (RefusalBlock block) =
  object
    ( [ "type" .= ("refusal" :: Text)
      , "refusal" .= refusalBlockRefusal block
      ]
        <> blockMetadata (refusalBlockId block) (refusalBlockIndex block) (refusalBlockExtras block)
        <> unknownFieldPairs (refusalBlockUnknownFields block)
    )
contentBlockToValue (ToolCallBlock block) =
  object
    ( [ "type" .= ("tool_call" :: Text)
      , "id" .= toolCallBlockId block
      , "name" .= toolCallBlockName block
      , "args" .= toolCallBlockArgs block
      ]
        <> blockMetadata Nothing (toolCallBlockIndex block) (toolCallBlockExtras block)
        <> unknownFieldPairs (toolCallBlockUnknownFields block)
    )
contentBlockToValue (ToolCallChunkBlock block) =
  object
    ( [ "type" .= ("tool_call_chunk" :: Text)
      , "id" .= toolCallChunkBlockId block
      , "name" .= toolCallChunkBlockName block
      , "args" .= toolCallChunkBlockArgs block
      ]
        <> blockMetadata Nothing (toolCallChunkBlockIndex block) (toolCallChunkBlockExtras block)
        <> unknownFieldPairs (toolCallChunkBlockUnknownFields block)
    )
contentBlockToValue (InvalidToolCallBlock block) =
  object
    ( [ "type" .= ("invalid_tool_call" :: Text)
      , "id" .= invalidToolCallBlockId block
      , "name" .= invalidToolCallBlockName block
      , "args" .= invalidToolCallBlockArgs block
      , "error" .= invalidToolCallBlockError block
      ]
        <> blockMetadata Nothing (invalidToolCallBlockIndex block) (invalidToolCallBlockExtras block)
        <> unknownFieldPairs (invalidToolCallBlockUnknownFields block)
    )
contentBlockToValue (ServerToolCallBlock block) =
  object
    ( [ "type" .= ("server_tool_call" :: Text)
      , "id" .= serverToolCallBlockId block
      , "name" .= serverToolCallBlockName block
      , "args" .= serverToolCallBlockArgs block
      ]
        <> blockMetadata Nothing (serverToolCallBlockIndex block) (serverToolCallBlockExtras block)
        <> unknownFieldPairs (serverToolCallBlockUnknownFields block)
    )
contentBlockToValue (ServerToolCallChunkBlock block) =
  object
    ( ["type" .= ("server_tool_call_chunk" :: Text)]
        <> optionalText "id" (serverToolCallChunkBlockId block)
        <> optionalText "name" (serverToolCallChunkBlockName block)
        <> optionalText "args" (serverToolCallChunkBlockArgs block)
        <> blockMetadata Nothing (serverToolCallChunkBlockIndex block) (serverToolCallChunkBlockExtras block)
        <> unknownFieldPairs (serverToolCallChunkBlockUnknownFields block)
    )
contentBlockToValue (ServerToolResultBlock block) =
  object
    ( [ "type" .= ("server_tool_result" :: Text)
      , "tool_call_id" .= serverToolResultBlockToolCallId block
      , "status" .= serverToolStatusToValue (serverToolResultBlockStatus block)
      ]
        <> optionalText "id" (serverToolResultBlockId block)
        <> optionalValue "output" (serverToolResultBlockOutput block)
        <> blockMetadata Nothing (serverToolResultBlockIndex block) (serverToolResultBlockExtras block)
        <> unknownFieldPairs (serverToolResultBlockUnknownFields block)
    )
contentBlockToValue (ImageBlock block) =
  dataBlockToValue
    "image"
    (dataFieldsOfImage block)
    (imageBlockId block)
    (imageBlockIndex block)
    (imageBlockExtras block)
    (imageBlockUnknownFields block)
contentBlockToValue (AudioBlock block) =
  dataBlockToValue
    "audio"
    (dataFieldsOfAudio block)
    (audioBlockId block)
    (audioBlockIndex block)
    (audioBlockExtras block)
    (audioBlockUnknownFields block)
contentBlockToValue (VideoBlock block) =
  dataBlockToValue
    "video"
    (dataFieldsOfVideo block)
    (videoBlockId block)
    (videoBlockIndex block)
    (videoBlockExtras block)
    (videoBlockUnknownFields block)
contentBlockToValue (FileBlock block) =
  dataBlockToValue
    "file"
    (dataFieldsOfFile block)
    (fileBlockId block)
    (fileBlockIndex block)
    (fileBlockExtras block)
    (fileBlockUnknownFields block)
contentBlockToValue (TextPlainBlock block) =
  object
    ( [ "type" .= ("text-plain" :: Text)
      , "mime_type" .= ("text/plain" :: Text)
      ]
        <> optionalText "text" (plainTextBlockText block)
        <> optionalText "title" (plainTextBlockTitle block)
        <> optionalText "context" (plainTextBlockContext block)
        <> optionalText "file_id" (plainTextBlockFileId block)
        <> optionalText "url" (plainTextBlockUrl block)
        <> optionalText "base64" (plainTextBlockBase64 block)
        <> blockMetadata (plainTextBlockId block) (plainTextBlockIndex block) (plainTextBlockExtras block)
        <> unknownFieldPairs (plainTextBlockUnknownFields block)
    )
contentBlockToValue (NonStandardBlock block)
  | nonStandardBlockTyped block =
      object
        ( [ "type" .= ("non_standard" :: Text)
          , "value" .= nonStandardBlockValue block
          ]
            <> optionalText "id" (nonStandardBlockId block)
            <> optionalIndex (nonStandardBlockIndex block)
        )
  | otherwise =
      withMetadata
        (nonStandardBlockValue block)
        (nonStandardBlockId block)
        (nonStandardBlockIndex block)

-- | Collect the source fields of an image.
dataFieldsOfImage :: ImageContentBlock -> DataFields
dataFieldsOfImage block =
  DataFields
    { dataFieldFileId = imageBlockFileId block
    , dataFieldMimeType = imageBlockMimeType block
    , dataFieldUrl = imageBlockUrl block
    , dataFieldBase64 = imageBlockBase64 block
    }

-- | Collect the source fields of an audio.
dataFieldsOfAudio :: AudioContentBlock -> DataFields
dataFieldsOfAudio block =
  DataFields
    { dataFieldFileId = audioBlockFileId block
    , dataFieldMimeType = audioBlockMimeType block
    , dataFieldUrl = audioBlockUrl block
    , dataFieldBase64 = audioBlockBase64 block
    }

-- | Collect the source fields of a video.
dataFieldsOfVideo :: VideoContentBlock -> DataFields
dataFieldsOfVideo block =
  DataFields
    { dataFieldFileId = videoBlockFileId block
    , dataFieldMimeType = videoBlockMimeType block
    , dataFieldUrl = videoBlockUrl block
    , dataFieldBase64 = videoBlockBase64 block
    }

-- | Collect the source fields of a file.
dataFieldsOfFile :: FileContentBlock -> DataFields
dataFieldsOfFile block =
  DataFields
    { dataFieldFileId = fileBlockFileId block
    , dataFieldMimeType = fileBlockMimeType block
    , dataFieldUrl = fileBlockUrl block
    , dataFieldBase64 = fileBlockBase64 block
    }

-- | Write a data block from its kind, its source fields and its shared parts.
dataBlockToValue ::
  Text ->
  DataFields ->
  Maybe Text ->
  Maybe BlockIndex ->
  Map Text Value ->
  Map Text Value ->
  Value
dataBlockToValue kind fields identifier index extras unknowns =
  object
    ( ["type" .= kind]
        <> optionalText "file_id" (dataFieldFileId fields)
        <> optionalText "mime_type" (dataFieldMimeType fields)
        <> optionalText "url" (dataFieldUrl fields)
        <> optionalText "base64" (dataFieldBase64 fields)
        <> blockMetadata identifier index extras
        <> unknownFieldPairs unknowns
    )

-- | Write the shared optional parts of a block that are present.
blockMetadata :: Maybe Text -> Maybe BlockIndex -> Map Text Value -> [Pair]
blockMetadata identifier index extras =
  optionalText "id" identifier
    <> optionalIndex index
    <> optionalExtras extras

-- | Write the flat fields an arm does not interpret.
unknownFieldPairs :: Map Text Value -> [Pair]
unknownFieldPairs fields
  | Map.null fields = []
  | otherwise =
      [ Key.fromText key .= value
      | (key, value) <- Map.toList fields
      ]

-- | Read the flat fields of an object the arm does not interpret.
blockUnknownFields :: [Text] -> KeyMap.KeyMap Value -> Map Text Value
blockUnknownFields known objectValue =
  Map.filterWithKey
    (\key _ -> not (key `elem` known))
    (objectEntries objectValue)

-- | The members of a JSON object keyed by their text names.
objectEntries :: KeyMap.KeyMap Value -> Map Text Value
objectEntries objectValue =
  Map.fromList [(Key.toText key, value) | (key, value) <- KeyMap.toList objectValue]

-- | Read a member of a JSON object.
lookupMember :: Key -> KeyMap.KeyMap Value -> Maybe Value
lookupMember = KeyMap.lookup

-- | Read a JSON array as an ordered list of content blocks.
--
-- A non-array value is read as the empty list, following the Python reader. Each
-- element is read with 'contentBlockFromValue'.
blocksFromValue :: Value -> [ContentBlock]
blocksFromValue (Array values) = map contentBlockFromValue (toList values)
blocksFromValue _ = []

-- | Write an ordered list of content blocks as a JSON array.
blocksToValue :: [ContentBlock] -> Value
blocksToValue = Array . Vector.fromList . map contentBlockToValue

-- | Read the annotations of a text block.
annotationsFromValue :: Maybe Value -> [Annotation]
annotationsFromValue (Just (Array values)) = map annotationFromValue (toList values)
annotationsFromValue _ = []

-- | Read one annotation.
annotationFromValue :: Value -> Annotation
annotationFromValue value@(Object objectValue)
  | lookupText "type" objectValue == Just "citation" =
      CitationAnnotation
        Citation
          { citationId = lookupText "id" objectValue
          , citationUrl = lookupText "url" objectValue
          , citationTitle = lookupText "title" objectValue
          , citationStartIndex = lookupInt "start_index" objectValue
          , citationEndIndex = lookupInt "end_index" objectValue
          , citationCitedText = lookupText "cited_text" objectValue
          , citationExtras = lookupExtras objectValue
          }
  | lookupText "type" objectValue == Just "non_standard_annotation" =
      NonStandardAnnotation
        NonStandardAnnotationData
          { nonStandardAnnotationId = lookupText "id" objectValue
          , nonStandardAnnotationValue = lookupObjectValue "value" objectValue
          }
  | otherwise =
      NonStandardAnnotation
        NonStandardAnnotationData
          { nonStandardAnnotationId = Nothing
          , nonStandardAnnotationValue = value
          }
annotationFromValue value =
  NonStandardAnnotation
    NonStandardAnnotationData
      { nonStandardAnnotationId = Nothing
      , nonStandardAnnotationValue = value
      }

-- | Write one annotation.
annotationToValue :: Annotation -> Value
annotationToValue (CitationAnnotation citation) =
  object
    ( [ "type" .= ("citation" :: Text)
      ]
        <> optionalText "id" (citationId citation)
        <> optionalText "url" (citationUrl citation)
        <> optionalText "title" (citationTitle citation)
        <> optionalInt "start_index" (citationStartIndex citation)
        <> optionalInt "end_index" (citationEndIndex citation)
        <> optionalText "cited_text" (citationCitedText citation)
        <> optionalExtras (citationExtras citation)
    )
annotationToValue (NonStandardAnnotation annotation) =
  object
    ( ["type" .= ("non_standard_annotation" :: Text)]
        <> optionalText "id" (nonStandardAnnotationId annotation)
        <> ["value" .= nonStandardAnnotationValue annotation]
    )

-- | Add the optional annotations of a text block, skipping an empty list.
optionalAnnotations :: [Annotation] -> [Pair]
optionalAnnotations [] = []
optionalAnnotations annotations =
  ["annotations" .= map annotationToValue annotations]

-- | Write an optional text field, skipping it when the text is absent.
optionalText :: Key -> Maybe Text -> [Pair]
optionalText _ Nothing = []
optionalText key (Just text) = [key .= text]

-- | Write an optional integer field, skipping it when the integer is absent.
optionalInt :: Key -> Maybe Int -> [Pair]
optionalInt _ Nothing = []
optionalInt key (Just value) = [key .= value]

-- | Write an optional JSON field, skipping it when the value is absent.
optionalValue :: Key -> Maybe Value -> [Pair]
optionalValue _ Nothing = []
optionalValue key (Just value) = [key .= value]

-- | Write the optional position of a block.
optionalIndex :: Maybe BlockIndex -> [Pair]
optionalIndex Nothing = []
optionalIndex (Just index) = ["index" .= blockIndexToValue index]

-- | Write the optional extraneous fields of a block.
optionalExtras :: Map Text Value -> [Pair]
optionalExtras extras
  | Map.null extras = []
  | otherwise = ["extras" .= extrasValue extras]

-- | Write a map of extra fields as a JSON object.
extrasValue :: Map Text Value -> Value
extrasValue extras =
  Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- Map.toList extras])

-- | Add the identifier and the position of an unknown provider object back to it.
withMetadata :: Value -> Maybe Text -> Maybe BlockIndex -> Value
withMetadata (Object objectValue) identifier index =
  Object (withIndex (withIdentifier objectValue))
  where
    withIdentifier :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
    withIdentifier =
      maybe id (\text -> KeyMap.insert "id" (String text)) identifier

    withIndex :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
    withIndex =
      maybe id (\position -> KeyMap.insert "index" (blockIndexToValue position)) index
withMetadata value _ _ = value

-- | Read a text field of a JSON object.
lookupText :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupText key objectValue =
  case KeyMap.lookup key objectValue of
    Just (String text) -> Just text
    _ -> Nothing

-- | Read an integer field of a JSON object.
lookupInt :: Key -> KeyMap.KeyMap Value -> Maybe Int
lookupInt key objectValue =
  case KeyMap.lookup key objectValue of
    Just value ->
      case fromJSON value of
        Success intValue -> Just intValue
        Error _ -> Nothing
    Nothing -> Nothing

-- | Read an object field of a JSON object, answering the empty object when absent.
lookupObjectValue :: Key -> KeyMap.KeyMap Value -> Value
lookupObjectValue key objectValue = fromMaybe (Object KeyMap.empty) (lookupMember key objectValue)

-- | The empty JSON object.
emptyObject :: Value
emptyObject = Object KeyMap.empty

-- | Read the position field of a JSON object.
lookupIndex :: KeyMap.KeyMap Value -> Maybe BlockIndex
lookupIndex objectValue =
  case KeyMap.lookup "index" objectValue of
    Just value -> blockIndexFromValue value
    Nothing -> Nothing

-- | Read a block position from a JSON value.
blockIndexFromValue :: Value -> Maybe BlockIndex
blockIndexFromValue (String text) = Just (BlockIndexText text)
blockIndexFromValue value@(Number _) =
  case fromJSON value of
    Success intValue -> Just (BlockIndexInt intValue)
    Error _ -> Nothing
blockIndexFromValue _ = Nothing

-- | Write a block position as a JSON value.
blockIndexToValue :: BlockIndex -> Value
blockIndexToValue (BlockIndexInt value) = toJSON value
blockIndexToValue (BlockIndexText text) = String text

-- | Read the extra fields of a JSON object.
lookupExtras :: KeyMap.KeyMap Value -> Map Text Value
lookupExtras objectValue =
  case KeyMap.lookup "extras" objectValue of
    Just (Object extras) ->
      Map.fromList
        [ (Key.toText key, value)
        | (key, value) <- KeyMap.toList extras
        ]
    _ -> Map.empty

-- | Why a factory refused to build a block.
--
-- 'ContentMissingSource' and 'ContentMissingMimeType' come from the factories of
-- the data blocks; 'ContentUnsupportedBlock' and 'ContentFileUrlUnsupported'
-- come from the reverse conversions, which refuse a block kind the request
-- format cannot carry.
data ContentError
  = ContentMissingSource !Text
  -- ^ None of @url@, @base64@ and @file_id@ named a source.
  | ContentMissingMimeType !Text
  -- ^ Base64 data was given without a MIME type.
  | ContentUnsupportedBlock !Text
  -- ^ The request format cannot carry the block kind.
  | ContentFileUrlUnsupported !Text
  -- ^ The request format cannot carry a file given by URL.
  deriving stock (Eq, Show)

-- | The text the factories answer when a block names no source.
missingSourceMessage :: Text
missingSourceMessage = "Must provide one of: url, base64, or file_id"

-- | The text the factories answer when base64 data carries no MIME type.
missingMimeTypeMessage :: Text
missingMimeTypeMessage = "mime_type is required when using base64 data"

-- | The options the factories share: an identifier, a position and extra fields.
--
-- A factory whose block carries no identifier generates one with
-- 'contentAutoId'. The extra fields whose value is JSON @null@ are dropped, as
-- the Python keyword arguments keep only the fields that name a value.
data CreateOptions = CreateOptions
  { createOptionId :: !(Maybe Text)
  -- ^ The identifier of the block; the factory generates one when absent.
  , createOptionIndex :: !(Maybe BlockIndex)
  -- ^ The optional position of the block in a streamed list.
  , createOptionExtras :: !(Map Text Value)
  -- ^ The extra fields carried alongside the block.
  }

-- | The options a factory fills in itself.
defaultCreateOptions :: CreateOptions
defaultCreateOptions = CreateOptions Nothing Nothing Map.empty

-- | The extra fields of the options, without the fields whose value is null.
createOptionsExtras :: CreateOptions -> Map Text Value
createOptionsExtras options =
  Map.filter (not . isNullValue) (createOptionExtras options)

-- | Whether a JSON value is @null@.
isNullValue :: Value -> Bool
isNullValue Null = True
isNullValue _ = False

-- | The first error of the checks, when a factory is refused.
firstError :: [Maybe ContentError] -> Maybe ContentError
firstError checks =
  case [Just err | Just err <- checks] of
    Just err : _ -> Just err
    _ -> Nothing

-- | The prefix of a block identifier that LangChain generated automatically.
--
-- The message layer defines the same constant for the message identifiers; the
-- factories of this module cannot import it because 'LangChain.Core.Messages.Base'
-- reads the blocks of this module.
contentAutoPrefix :: Text
contentAutoPrefix = "lc_"

-- | Return an identifier, generating a version 4 UUID when absent.
--
-- A present identifier is returned unchanged, so the generation is observable
-- only in the blocks whose caller gives no identifier. A generated identifier
-- is 'contentAutoPrefix' followed by a version 4 UUID, matching the Python
-- @ensure_id@.
contentAutoId :: Maybe Text -> IO Text
contentAutoId (Just identifier) = pure identifier
contentAutoId Nothing = (contentAutoPrefix <>) . UUID.toText <$> UUID.nextRandom

-- | Build a text block from its text, its options and its annotations.
--
-- The factory generates an identifier when the options name none and keeps the
-- extra fields whose value is not null.
createTextBlock :: Text -> CreateOptions -> Maybe [Annotation] -> IO (Either ContentError ContentBlock)
createTextBlock text options annotations = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . TextBlock $
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = fromMaybe [] annotations
      , textBlockId = Just identifier
      , textBlockIndex = createOptionIndex options
      , textBlockExtras = createOptionsExtras options
      }

-- | Build a reasoning block from its reasoning text, which defaults to empty.
createReasoningBlock :: Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createReasoningBlock reasoning options = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . ReasoningBlock $
    ReasoningContentBlock
      { reasoningBlockReasoning = Just (fromMaybe "" reasoning)
      , reasoningBlockId = Just identifier
      , reasoningBlockIndex = createOptionIndex options
      , reasoningBlockExtras = createOptionsExtras options
      , reasoningBlockUnknownFields = Map.empty
      }

-- | Build a tool-call block from its name, its arguments and its options.
--
-- The factory generates an identifier when the options name none, as the Python
-- @create_tool_call@ does for a call without one.
createToolCallBlock :: Text -> Value -> CreateOptions -> IO (Either ContentError ContentBlock)
createToolCallBlock name args options = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . ToolCallBlock $
    ToolCallContentBlock
      { toolCallBlockId = Just identifier
      , toolCallBlockName = name
      , toolCallBlockArgs = args
      , toolCallBlockIndex = createOptionIndex options
      , toolCallBlockExtras = createOptionsExtras options
      , toolCallBlockUnknownFields = Map.empty
      }

-- | Build a citation from its source fields and its options.
--
-- The factory generates an identifier when the options name none. The start and
-- end indices are offsets of the response text, not of the source document.
createCitation ::
  CreateOptions ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  IO (Either ContentError Annotation)
createCitation options url title startIndex endIndex citedText = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . CitationAnnotation $
    Citation
      { citationId = Just identifier
      , citationUrl = url
      , citationTitle = title
      , citationStartIndex = startIndex
      , citationEndIndex = endIndex
      , citationCitedText = citedText
      , citationExtras = createOptionsExtras options
      }

-- | Build a non-standard block from its value object, its identifier and index.
--
-- The factory generates an identifier when the options name none. The block
-- carries no extras: provider-specific data belongs in the value.
createNonStandardBlock :: Value -> CreateOptions -> IO (Either ContentError ContentBlock)
createNonStandardBlock value options = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . NonStandardBlock $
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = value
      , nonStandardBlockId = Just identifier
      , nonStandardBlockIndex = createOptionIndex options
      }

-- | Check the source the data factories share.
--
-- A block with none of @url@, @base64@ and @file_id@ is refused.
sourceCheck :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe ContentError
sourceCheck url base64 fileId
  | hasSource url base64 fileId = Nothing
  | otherwise = Just (ContentMissingSource missingSourceMessage)

-- | Check the MIME type the audio, the video and the file factories require.
mimeCheck :: Maybe Text -> Maybe Text -> Maybe ContentError
mimeCheck base64 mimeType
  | isJust base64, isNoText mimeType = Just (ContentMissingMimeType missingMimeTypeMessage)
  | otherwise = Nothing
  where
    isNoText Nothing = True
    isNoText (Just text) = Text.null text

-- | Whether at least one source field names data.
hasSource :: Maybe Text -> Maybe Text -> Maybe Text -> Bool
hasSource url base64 fileId =
  isJust url || isJust base64 || isJust fileId

-- | Build an image block.
--
-- The factory refuses a block with no source and, unlike the factories of the
-- other data kinds, accepts base64 data without a MIME type.
createImageBlock ::
  Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createImageBlock url base64 fileId mimeType options =
  case sourceCheck url base64 fileId of
    Just err -> pure (Left err)
    Nothing -> do
      (identifier, extras) <- autoParts options
      pure . Right . ImageBlock $
        ImageContentBlock
          { imageBlockFileId = fileId
          , imageBlockMimeType = mimeType
          , imageBlockUrl = url
          , imageBlockBase64 = base64
          , imageBlockId = Just identifier
          , imageBlockIndex = createOptionIndex options
          , imageBlockExtras = extras
          , imageBlockUnknownFields = Map.empty
          }

-- | Build an audio block, which refuses base64 data without a MIME type.
createAudioBlock ::
  Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createAudioBlock url base64 fileId mimeType options =
  dataFactory audioWrap url base64 fileId mimeType options

-- | Build a video block, which refuses base64 data without a MIME type.
createVideoBlock ::
  Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createVideoBlock url base64 fileId mimeType options =
  dataFactory videoWrap url base64 fileId mimeType options

-- | Build a file block, which refuses base64 data without a MIME type.
createFileBlock ::
  Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createFileBlock url base64 fileId mimeType options =
  dataFactory fileWrap url base64 fileId mimeType options

-- | Build a data block of the given kind after the shared checks.
dataFactory ::
  (DataFields -> Maybe Text -> Maybe BlockIndex -> Map Text Value -> ContentBlock) ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  CreateOptions ->
  IO (Either ContentError ContentBlock)
dataFactory wrap url base64 fileId mimeType options =
  case firstError [sourceCheck url base64 fileId, mimeCheck base64 mimeType] of
    Just err -> pure (Left err)
    Nothing -> do
      (identifier, extras) <- autoParts options
      let fields =
            DataFields
              { dataFieldFileId = fileId
              , dataFieldMimeType = mimeType
              , dataFieldUrl = url
              , dataFieldBase64 = base64
              }
      pure . Right $ wrap fields (Just identifier) (createOptionIndex options) extras

-- | Build an audio block from its checked fields.
audioWrap :: DataFields -> Maybe Text -> Maybe BlockIndex -> Map Text Value -> ContentBlock
audioWrap fields identifier index extras =
  AudioBlock
    AudioContentBlock
      { audioBlockFileId = dataFieldFileId fields
      , audioBlockMimeType = dataFieldMimeType fields
      , audioBlockUrl = dataFieldUrl fields
      , audioBlockBase64 = dataFieldBase64 fields
      , audioBlockId = identifier
      , audioBlockIndex = index
      , audioBlockExtras = extras
      , audioBlockUnknownFields = Map.empty
      }

-- | Build a video block from its checked fields.
videoWrap :: DataFields -> Maybe Text -> Maybe BlockIndex -> Map Text Value -> ContentBlock
videoWrap fields identifier index extras =
  VideoBlock
    VideoContentBlock
      { videoBlockFileId = dataFieldFileId fields
      , videoBlockMimeType = dataFieldMimeType fields
      , videoBlockUrl = dataFieldUrl fields
      , videoBlockBase64 = dataFieldBase64 fields
      , videoBlockId = identifier
      , videoBlockIndex = index
      , videoBlockExtras = extras
      , videoBlockUnknownFields = Map.empty
      }

-- | Build a file block from its checked fields.
fileWrap :: DataFields -> Maybe Text -> Maybe BlockIndex -> Map Text Value -> ContentBlock
fileWrap fields identifier index extras =
  FileBlock
    FileContentBlock
      { fileBlockFileId = dataFieldFileId fields
      , fileBlockMimeType = dataFieldMimeType fields
      , fileBlockUrl = dataFieldUrl fields
      , fileBlockBase64 = dataFieldBase64 fields
      , fileBlockId = identifier
      , fileBlockIndex = index
      , fileBlockExtras = extras
      , fileBlockUnknownFields = Map.empty
      }

-- | Build the generated identifier and the extra fields of the options.
autoParts :: CreateOptions -> IO (Text, Map Text Value)
autoParts options = do
  identifier <- contentAutoId (createOptionId options)
  pure (identifier, createOptionsExtras options)

-- | Build a plain-text document block.
--
-- The MIME type is always @text\\/plain@ and no source is required, as the
-- Python @create_plaintext_block@ performs no source check.
createPlainTextBlock ::
  Maybe Text -> Maybe Text -> Maybe Text -> CreateOptions -> IO (Either ContentError ContentBlock)
createPlainTextBlock text title context options = do
  identifier <- contentAutoId (createOptionId options)
  pure . Right . TextPlainBlock $
    PlainTextContentBlock
      { plainTextBlockText = text
      , plainTextBlockTitle = title
      , plainTextBlockContext = context
      , plainTextBlockFileId = Nothing
      , plainTextBlockUrl = Nothing
      , plainTextBlockBase64 = Nothing
      , plainTextBlockId = Just identifier
      , plainTextBlockIndex = createOptionIndex options
      , plainTextBlockExtras = createOptionsExtras options
      , plainTextBlockUnknownFields = Map.empty
      }

-- | The type literals of the multimodal data blocks of either version.
dataContentBlockTypes :: [Text]
dataContentBlockTypes = ["image", "video", "audio", "text-plain", "file"]

-- | Whether a JSON block carries multimodal data.
--
-- The predicate accepts the five data kinds when one of their source fields is
-- present, and the legacy blocks whose @source_type@ names a source that is
-- also present, so an old-style image by URL or by base64 answer yes too.
isDataContentBlock :: Value -> Bool
isDataContentBlock (Object objectValue)
  | Just kind <- lookupText "type" objectValue
  , kind `elem` dataContentBlockTypes
  , any (`KeyMap.member` objectValue) ["url", "base64", "file_id", "text"] =
      True
  | Just kind <- lookupText "type" objectValue
  , kind `elem` dataContentBlockTypes
  , Just (String sourceType) <- KeyMap.lookup "source_type" objectValue =
      (sourceType == "url" && KeyMap.member "url" objectValue)
        || (sourceType == "base64" && KeyMap.member "data" objectValue)
        || (sourceType == "id" && KeyMap.member "id" objectValue)
        || (sourceType == "text" && KeyMap.member "url" objectValue)
  | otherwise = False
isDataContentBlock _ = False

-- | Whether a block is one of the multimodal data arms.
isDataBlock :: ContentBlock -> Bool
isDataBlock (ImageBlock _) = True
isDataBlock (AudioBlock _) = True
isDataBlock (VideoBlock _) = True
isDataBlock (FileBlock _) = True
isDataBlock (TextPlainBlock _) = True
isDataBlock _ = False

