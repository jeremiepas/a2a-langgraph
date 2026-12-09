-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Anthropic content-block translator.
--
-- The translation follows the Python
-- @messages/block_translators/anthropic.py@: a @text@ item becomes a text
-- block with its citations, a @thinking@ item a reasoning block with the
-- unknown fields such as @signature@ in the extras, a @refusal@ item a
-- refusal block, a @tool_use@ item a tool-call block, a @server_tool_use@
-- item a server tool call with the @code_execution@ tool renamed, a
-- @mcp_tool_use@ item a server tool call named @remote_mcp@ whose tool name
-- sits in the extras, an @input_json_delta@ item the tool-call chunk of its
-- stream, and every @*_tool_result@ item a server tool result whose status is
-- an error when the object carries an @error_code@ or sets @is_error@. A
-- @document@ or @image@ item whose source is base64 data, a URL or a file
-- identifier, or inline text for a document, becomes a file, image or
-- plain-text block; a malformed source stays a non-standard block, whose
-- wrapper lifts the item index. When the response metadata carries the
-- @refusal@ stop reason and the content built no refusal block, the
-- translation appends one refusal block built from the stop details. The
-- translation is a pure function of the view, so the source content is never
-- changed.
module LangChain.Core.Messages.Content.Anthropic
  ( anthropicTranslator
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Key as Key
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Map.Strict as Map
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , PlainTextContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  , NonStandardAnnotation (..)
  )

import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  , nonStandardBlock
  , populateExtras
  , viewContentBlocks
  )

-- | The translator of the Anthropic provider.
--
-- A whole message and a chunk answer the same content blocks; a chunk whose
-- content is empty, which is not the last of its stream and which carries
-- tool-call fragments answers the fragments as tool-call chunk blocks.
anthropicTranslator :: Translator
anthropicTranslator = Translator
  { translateMessage = anthropicMessage
  , translateChunk = anthropicChunk
  }

-- | Translate a whole Anthropic message into its standard blocks.
anthropicMessage :: MessageView -> Maybe [ContentBlock]
anthropicMessage view = Just (blocksOf view <> stopRefusalBlocks view (blocksOf view))

-- | Translate the content of an Anthropic chunk.
anthropicChunk :: MessageView -> Maybe [ContentBlock]
anthropicChunk view = Just (blocksOf view <> isolatedChunkBlocks view)

-- | The content blocks of a view.
blocksOf :: MessageView -> [ContentBlock]
blocksOf view = case viewContent view of
  String text
    | Text.null text -> []
    | otherwise -> [plainTextBlock text]
  _ -> concatMap blockFromValue (viewContentBlocks view)

-- | The tool-call chunk blocks of a chunk view that streams calls in
-- isolation.
isolatedChunkBlocks :: MessageView -> [ContentBlock]
isolatedChunkBlocks view
  | viewIsChunk view
      && viewChunkPosition view /= Just ChunkPositionLast
      && null (viewContentBlocks view) =
      map toolCallChunkFromValue (viewToolCallChunks view)
  | otherwise = []

-- | Read one content item of the Anthropic dialect.
blockFromValue :: Value -> [ContentBlock]
blockFromValue item = case blockTypeOf item of
  Just "text" -> [textBlockFromValue item]
  Just "thinking" -> [thinkingBlockFromValue item]
  Just "refusal" -> [refusalBlockFromValue item]
  Just "tool_use" -> [toolUseBlockFromValue item]
  Just "server_tool_use" -> [serverToolUseBlockFromValue item]
  Just "mcp_tool_use" -> [mcpToolUseBlockFromValue item]
  Just resultType
    | "_tool_result" `Text.isSuffixOf` resultType ->
        [toolResultBlockFromValue item resultType]
  Just "document" -> documentBlockFromValue item
  Just "image" -> imageBlockFromValue item
  Just "input_json_delta" -> [inputJsonDeltaFromValue item]
  _ -> [nonStandardBlock item]

-- | Build one text block from a @text@ item, with its citations.
textBlockFromValue :: Value -> ContentBlock
textBlockFromValue item =
  TextBlock
    TextContentBlock
      { textBlockText = textWithFallback "" "text" item
      , textBlockAnnotations = map annotationFromValue (citationsOf item)
      , textBlockId = fieldText "id" item
      , textBlockIndex = readIndex item
      , textBlockExtras =
          populateExtras ["type", "text", "citations", "index", "id"] item
      }
  where
    citationsOf object = case fieldOf "citations" object of
      Just (Array values) -> toList values
      _ -> []

-- | Read one citation of the Anthropic dialect as a standard annotation.
annotationFromValue :: Value -> Annotation
annotationFromValue citation
  | fieldText "cited_text" citation /= Nothing
      || fieldText "title" citation /= Nothing =
      CitationAnnotation
        Citation
          { citationId = fieldText "id" citation
          , citationUrl = fieldText "url" citation
          , citationTitle = fieldText "title" citation
          , citationStartIndex = fieldInt "start_index" citation
          , citationEndIndex = fieldInt "end_index" citation
          , citationCitedText = fieldText "cited_text" citation
          , citationExtras =
              populateExtras
                ["type", "cited_text", "id", "title", "url", "start_index", "end_index"]
                citation
          }
  | otherwise =
      NonStandardAnnotation
        NonStandardAnnotationData
          { nonStandardAnnotationId = fieldText "id" citation
          , nonStandardAnnotationValue = citation
          }

-- | Build one text block without annotations, for a string content.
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

-- | Build one reasoning block from a @thinking@ item.
--
-- The unknown flat fields, for example the signature, stay in the extras.
thinkingBlockFromValue :: Value -> ContentBlock
thinkingBlockFromValue item =
  ReasoningBlock
    ReasoningContentBlock
      { reasoningBlockReasoning = fieldText "thinking" item
      , reasoningBlockId = Nothing
      , reasoningBlockIndex = readIndex item
      , reasoningBlockExtras = populateExtras ["type", "thinking", "index", "id"] item
      , reasoningBlockUnknownFields = Map.empty
      }

-- | Build one refusal block from a @refusal@ item.
refusalBlockFromValue :: Value -> ContentBlock
refusalBlockFromValue item =
  RefusalBlock
    RefusalContentBlock
      { refusalBlockRefusal = textWithFallback "" "refusal" item
      , refusalBlockId = Nothing
      , refusalBlockIndex = readIndex item
      , refusalBlockExtras = populateExtras ["type", "refusal", "index", "id"] item
      , refusalBlockUnknownFields = Map.empty
      }

-- | Build one tool-call block from a @tool_use@ item.
--
-- The @caller@ and @toolset_name@ fields, when the item carries them, stay in
-- the extras.
toolUseBlockFromValue :: Value -> ContentBlock
toolUseBlockFromValue item =
  ToolCallBlock
    ToolCallContentBlock
      { toolCallBlockId = fieldText "id" item
      , toolCallBlockName = textWithFallback "" "name" item
      , toolCallBlockArgs = objectWithFallback "input" item
      , toolCallBlockIndex = readIndex item
      , toolCallBlockExtras = populateExtras ["type", "id", "name", "input", "index"] item
      , toolCallBlockUnknownFields = Map.empty
      }

-- | Build one tool-call chunk block from a streamed tool-call fragment.
toolCallChunkFromValue :: Value -> ContentBlock
toolCallChunkFromValue fragment =
  ToolCallChunkBlock
    ToolCallChunkContentBlock
      { toolCallChunkBlockId = fieldText "id" fragment
      , toolCallChunkBlockName = fieldText "name" fragment
      , toolCallChunkBlockArgs = fieldText "args" fragment
      , toolCallChunkBlockIndex = readIndex fragment
      , toolCallChunkBlockExtras =
          populateExtras ["type", "id", "name", "args", "index"] fragment
      , toolCallChunkBlockUnknownFields = Map.empty
      }

-- | Build one server tool call from a @server_tool_use@ item, renaming the
-- @code_execution@ tool to @code_interpreter@.
serverToolUseBlockFromValue :: Value -> ContentBlock
serverToolUseBlockFromValue item =
  ServerToolCallBlock
    ServerToolCallContentBlock
      { serverToolCallBlockId = textWithFallback "" "id" item
      , serverToolCallBlockName = renamedName
      , serverToolCallBlockArgs = objectWithFallback "input" item
      , serverToolCallBlockIndex = readIndex item
      , serverToolCallBlockExtras = populateExtras ["type", "id", "name", "input", "index"] item
      , serverToolCallBlockUnknownFields = Map.empty
      }
  where
    name = textWithFallback "" "name" item
    renamedName
      | name == "code_execution" = "code_interpreter"
      | otherwise = name

-- | Build one server tool call from an @mcp_tool_use@ item.
--
-- The call is named @remote_mcp@ and the tool name stays in the extras.
mcpToolUseBlockFromValue :: Value -> ContentBlock
mcpToolUseBlockFromValue item =
  ServerToolCallBlock
    ServerToolCallContentBlock
      { serverToolCallBlockId = textWithFallback "" "id" item
      , serverToolCallBlockName = "remote_mcp"
      , serverToolCallBlockArgs = objectWithFallback "input" item
      , serverToolCallBlockIndex = readIndex item
      , serverToolCallBlockExtras =
          Map.insert
            "tool_name"
            (valueWithFallback (String "") "name" item)
            (populateExtras ["type", "id", "name", "input", "index"] item)
      , serverToolCallBlockUnknownFields = Map.empty
      }

-- | Build one server tool result from a @*_tool_result@ item.
toolResultBlockFromValue :: Value -> Text -> ContentBlock
toolResultBlockFromValue item resultType =
  ServerToolResultBlock
    ServerToolResultContentBlock
      { serverToolResultBlockId = fieldText "id" item
      , serverToolResultBlockToolCallId = textWithFallback "" "tool_use_id" item
      , serverToolResultBlockStatus = resultStatus
      , serverToolResultBlockOutput = fieldOf "content" item
      , serverToolResultBlockIndex = readIndex item
      , serverToolResultBlockExtras =
          Map.insert
            "block_type"
            (String resultType)
            (populateExtras
              ["type", "id", "tool_use_id", "content", "error_code", "is_error", "index"]
              item)
      , serverToolResultBlockUnknownFields = Map.empty
      }
  where
    resultStatus
      | Just (String _) <- fieldOf "error_code" item = ServerToolStatusError
      | Just (Bool True) <- fieldOf "is_error" item = ServerToolStatusError
      | otherwise = ServerToolStatusSuccess

-- | Build the block of a @document@ item from its source.
documentBlockFromValue :: Value -> [ContentBlock]
documentBlockFromValue item = case sourceObject item of
  Nothing -> [nonStandardBlock item]
  Just source -> case blockTypeOf source of
    Just "base64" -> case (fieldText "data" source, fieldText "media_type" source) of
      (Just dataValue, Just mediaType) ->
        [ FileBlock
            FileContentBlock
              { fileBlockFileId = Nothing
              , fileBlockMimeType = Just mediaType
              , fileBlockUrl = Nothing
              , fileBlockBase64 = Just dataValue
              , fileBlockId = Nothing
              , fileBlockIndex = readIndex item
              , fileBlockExtras = extrasOf ["title"]
              , fileBlockUnknownFields = Map.empty
              }
        ]
      _ -> [nonStandardBlock item]
    Just "url" -> case fieldText "url" source of
      Just url -> [FileBlock (fileBlockOf (Just url) Nothing)]
      Nothing -> [nonStandardBlock item]
    Just "file_id" -> case fieldText "file_id" source of
      Just fileIdentifier -> [FileBlock (fileBlockOf Nothing (Just fileIdentifier))]
      Nothing -> [nonStandardBlock item]
    Just "text" -> case fieldText "data" source of
      Just textValue ->
        [ TextPlainBlock
            PlainTextContentBlock
              { plainTextBlockText = Just textValue
              , plainTextBlockTitle = fieldText "title" item
              , plainTextBlockContext = Nothing
              , plainTextBlockFileId = Nothing
              , plainTextBlockUrl = Nothing
              , plainTextBlockBase64 = Nothing
              , plainTextBlockId = Nothing
              , plainTextBlockIndex = readIndex item
              , plainTextBlockExtras = extrasOf []
              , plainTextBlockUnknownFields = Map.empty
              }
        ]
      Nothing -> [nonStandardBlock item]
    _ -> [nonStandardBlock item]
  where
    extrasOf keys = populateExtras (["type", "source", "index", "id"] <> keys) item

-- | Build the block of an @image@ item from its source.
imageBlockFromValue :: Value -> [ContentBlock]
imageBlockFromValue item = case sourceObject item of
  Nothing -> [nonStandardBlock item]
  Just source -> case blockTypeOf source of
    Just "base64" -> case (fieldText "data" source, fieldText "media_type" source) of
      (Just dataValue, Just mediaType) ->
        [ ImageBlock
            imageContentBlock
              { imageBlockMimeType = Just mediaType
              , imageBlockBase64 = Just dataValue
              , imageBlockId = Nothing
              , imageBlockIndex = readIndex item
              , imageBlockExtras =
                  populateExtras ["type", "source", "index", "id"] item
              }
        ]
      _ -> [nonStandardBlock item]
    Just "url" -> case fieldText "url" source of
      Just url ->
        [ ImageBlock
            imageContentBlock
              { imageBlockUrl = Just url
              , imageBlockId = Nothing
              , imageBlockIndex = readIndex item
              , imageBlockExtras =
                  populateExtras ["type", "source", "index", "id"] item
              }
        ]
      Nothing -> [nonStandardBlock item]
    Just "file_id" -> case fieldText "file_id" source of
      Just fileIdentifier ->
        [ ImageBlock
            imageContentBlock
              { imageBlockFileId = Just fileIdentifier
              , imageBlockId = Nothing
              , imageBlockIndex = readIndex item
              , imageBlockExtras =
                  populateExtras ["type", "source", "index", "id"] item
              }
        ]
      Nothing -> [nonStandardBlock item]
    _ -> [nonStandardBlock item]
  where
    imageContentBlock =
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

-- | Build one file block from its URL or its file identifier.
fileBlockOf :: Maybe Text -> Maybe Text -> FileContentBlock
fileBlockOf url fileIdentifier =
  FileContentBlock
      { fileBlockFileId = fileIdentifier
      , fileBlockMimeType = Nothing
      , fileBlockUrl = url
      , fileBlockBase64 = Nothing
      , fileBlockId = Nothing
      , fileBlockIndex = Nothing
      , fileBlockExtras = Map.empty
      , fileBlockUnknownFields = Map.empty
      }

-- | Build one tool-call chunk block from an @input_json_delta@ item.
inputJsonDeltaFromValue :: Value -> ContentBlock
inputJsonDeltaFromValue item =
  ToolCallChunkBlock
    ToolCallChunkContentBlock
      { toolCallChunkBlockId = Nothing
      , toolCallChunkBlockName = Nothing
      , toolCallChunkBlockArgs = fieldText "partial_json" item
      , toolCallChunkBlockIndex = readIndex item
      , toolCallChunkBlockExtras =
          populateExtras ["type", "partial_json", "index"] item
      , toolCallChunkBlockUnknownFields = Map.empty
      }

-- | The refusal blocks of the @refusal@ stop reason.
--
-- When the response metadata carries the @refusal@ stop reason and the
-- content built no refusal block, the translation appends one refusal block
-- built from the explanation and the category of the stop details, or an
-- empty refusal block when they are absent.
stopRefusalBlocks :: MessageView -> [ContentBlock] -> [ContentBlock]
stopRefusalBlocks view built =
  case Map.lookup "stop_reason" (viewResponseMetadata view) of
    Just (String "refusal")
      | not (any isRefusalBlock built) -> [refusalFromStopDetails stopDetails]
    _ -> []
  where
    stopDetails = Map.lookup "stop_details" (viewResponseMetadata view)
    isRefusalBlock (RefusalBlock _) = True
    isRefusalBlock _ = False

-- | Build the refusal block of the stop details.
refusalFromStopDetails :: Maybe Value -> ContentBlock
refusalFromStopDetails stopDetails =
  RefusalBlock
    RefusalContentBlock
      { refusalBlockRefusal = fromMaybe "" (stopDetails >>= fieldText "explanation")
      , refusalBlockId = Nothing
      , refusalBlockIndex = Nothing
      , refusalBlockExtras = extras
      , refusalBlockUnknownFields = Map.empty
      }
  where
    extras = case stopDetails >>= fieldText "category" of
      Just category -> Map.singleton "category" (String category)
      Nothing -> Map.empty

-- | The source object of a @document@ or @image@ item, when it is an object.
sourceObject :: Value -> Maybe Value
sourceObject item = case fieldOf "source" item of
  Just source@Object {} -> Just source
  _ -> Nothing

-- | The @type@ field of a JSON object.
blockTypeOf :: Value -> Maybe Text
blockTypeOf value = fieldText "type" value

-- | Read one member of a JSON object.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Read one member of a JSON object, when its value is text.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = fieldOf key value >>= asText

-- | Read one member of a JSON object, when its value is an integer.
fieldInt :: Text -> Value -> Maybe Int
fieldInt key value = case fieldOf key value of
  Just (Number number) -> Just (truncate number)
  _ -> Nothing

-- | Read a member of a JSON object as text, with a fallback.
textWithFallback :: Text -> Text -> Value -> Text
textWithFallback fallback key value = fromMaybe fallback (fieldText key value)

-- | Read a member of a JSON object as a JSON value, with a fallback.
valueWithFallback :: Value -> Text -> Value -> Value
valueWithFallback fallback key value = fromMaybe fallback (fieldOf key value)

-- | Read a member of a JSON object as an object, with the empty object as
-- the fallback.
objectWithFallback :: Text -> Value -> Value
objectWithFallback key value =
  fromMaybe (Object KeyMap.empty) (fieldOf key value)

-- | Read a JSON value as text.
asText :: Value -> Maybe Text
asText (String text) = Just text
asText _ = Nothing

-- | Read the @index@ field of a JSON object as a block position.
readIndex :: Value -> Maybe BlockIndex
readIndex value = case fieldOf "index" value of
  Just (String text) -> Just (BlockIndexText text)
  Just (Number number) -> Just (BlockIndexInt (truncate number))
  _ -> Nothing
