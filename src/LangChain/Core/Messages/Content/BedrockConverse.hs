-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core https://github.com/langchain-ai/langchain, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AWS Bedrock Converse content-block translator.
--
-- A whole message and a chunk answer the same blocks: a @text@ item a text
-- block with its citations, a @reasoning_content@ item a reasoning block with
-- the signature and the redacted content in the extras, a @tool_use@ item a
-- tool-call block that prefers the message tool calls, an @input_json_delta@
-- item the tool-call chunk of the single stream, and any other item a
-- non-standard block with the index lifted onto the wrapper. A message with
-- the empty text, empty additional arguments and no tool calls answers no
-- blocks, because Converse emits several chunks that only hold metadata.
-- 'convertFromConverseInput' converts the Converse input documents and images
-- to file, image and plain-text blocks. The translation is a pure function of
-- the view, so the source content is never changed.
module LangChain.Core.Messages.Content.BedrockConverse
  ( bedrockConverseTranslator
  , convertFromConverseInput
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Vector (toList)
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , ReasoningContentBlock (..)
  , TextContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  , populateExtras
  , toolCallArgs
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  , viewContentBlocks
  )

-- | The translator of the AWS Bedrock Converse provider.
--
-- A whole message and a chunk answer the same blocks; the chunk position and
-- the tool-call fragments only decide how a @tool_use@ or an
-- @input_json_delta@ item is read.
bedrockConverseTranslator :: Translator
bedrockConverseTranslator = Translator
  { translateMessage = Just . blocksOf
  , translateChunk = Just . blocksOf
  }

-- | The content blocks of a view.
--
-- An empty text of a message without tool calls and additional arguments
-- answers no blocks, because Converse emits chunks that only hold response
-- metadata; an empty text of a message with either answers one empty text
-- block; a non-empty text one text block; and a list content one block per
-- object item, with non-object items skipped.
blocksOf :: MessageView -> [ContentBlock]
blocksOf view = case viewContent view of
  String ""
    | not (Map.null (viewAdditionalKwargs view)) || not (null (viewToolCalls view)) ->
        [plainTextBlock ""]
    | otherwise -> []
  String text -> [plainTextBlock text]
  _ -> concatMap itemBlocks (viewContentBlocks view)
  where
    itemBlocks item
      | Object _ <- item = converseBlocksOf view item
      | otherwise = []

-- | The blocks of one Converse item.
converseBlocksOf :: MessageView -> Value -> [ContentBlock]
converseBlocksOf view item = case fieldText "type" item of
  Just "text" -> [textBlockFromValue item]
  Just "reasoning_content" -> [reasoningBlockFromValue item]
  Just "tool_use" -> [toolUseBlockFromValue view item]
  Just "input_json_delta" -> [inputJsonDeltaFromValue view item]
  _ -> [nonStandardFromValue item]

-- | Build one text block from a plain text.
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

-- | Build one text block from a @text@ item, with its citations.
textBlockFromValue :: Value -> ContentBlock
textBlockFromValue item =
  TextBlock
    TextContentBlock
      { textBlockText = fromMaybe "" (fieldText "text" item)
      , textBlockAnnotations = map citationFromValue (citationsOf item)
      , textBlockId = Nothing
      , textBlockIndex = indexField item
      , textBlockExtras = Map.empty
      }
  where
    citationsOf objectValue = case fieldOf "citations" objectValue of
      Just (Array items) -> toList items
      _ -> []

-- | Read one citation of a text block.
citationFromValue :: Value -> Annotation
citationFromValue item =
  CitationAnnotation
    Citation
      { citationId = Nothing
      , citationUrl = Nothing
      , citationTitle = nonEmpty (fieldText "title" item)
      , citationStartIndex = Nothing
      , citationEndIndex = Nothing
      , citationCitedText = citedTextOf item
      , citationExtras =
          populateExtras ["type", "source_content", "title", "index", "extras"] item
      }
  where
    citedTextOf objectValue = case fieldOf "source_content" objectValue of
      Just (Array items)
        | all isObject items' ->
            Just
              ( Text.concat [fromMaybe "" (fieldText "text" item') | item' <- items']
              )
        where
          items' = toList items
      _ -> Nothing

-- | Build one reasoning block from a @reasoning_content@ item.
--
-- The signature and the redacted content of the reasoning object join the
-- unknown members of the item in the extras.
reasoningBlockFromValue :: Value -> ContentBlock
reasoningBlockFromValue item =
  ReasoningBlock
    ReasoningContentBlock
      { reasoningBlockReasoning = nonEmpty (fieldText "text" reasoningObject)
      , reasoningBlockId = Nothing
      , reasoningBlockIndex = indexField item
      , reasoningBlockExtras = Map.union innerExtras outerExtras
      , reasoningBlockUnknownFields = Map.empty
      }
  where
    reasoningObject = fromMaybe Null (fieldOf "reasoning_content" item)
    innerExtras =
      Map.union
        (maybe Map.empty (\v -> Map.singleton "signature" v)
          (nonEmptyValue (fieldOf "signature" reasoningObject)))
        (maybe Map.empty (\v -> Map.singleton "redacted_content" v)
          (nonEmptyValue (fieldOf "redacted_content" reasoningObject)))
    outerExtras = populateExtras ["type", "reasoning_content", "index", "extras"] item

-- | Read a member, when its value is not the empty text.
nonEmptyValue :: Maybe Value -> Maybe Value
nonEmptyValue (Just (String text))
  | Text.null text = Nothing
nonEmptyValue maybeValue = maybeValue

-- | Build one tool-call block from a @tool_use@ item.
--
-- An isolated chunk whose single fragment is the call answers a tool-call
-- chunk; otherwise the message tool calls are preferred: a message with one
-- call, then the call whose identifier matches the item, and last the fields
-- of the item itself.
toolUseBlockFromValue :: MessageView -> Value -> ContentBlock
toolUseBlockFromValue view item
  | viewIsChunk view
  , [fragment] <- viewToolCallChunks view
  , viewChunkPosition view /= Just ChunkPositionLast =
      toolCallChunkFromValue fragment
  | Just call <- preferredCall =
      ToolCallBlock
        ToolCallContentBlock
          { toolCallBlockId = toolCallId call
          , toolCallBlockName = fromMaybe "" (toolCallName call)
          , toolCallBlockArgs = toolCallArgs call
          , toolCallBlockIndex = indexField item
          , toolCallBlockExtras = Map.empty
          , toolCallBlockUnknownFields = Map.empty
          }
  | otherwise =
      ToolCallBlock
        ToolCallContentBlock
          { toolCallBlockId = fieldText "id" item
          , toolCallBlockName = fromMaybe "" (fieldText "name" item)
          , toolCallBlockArgs = fromMaybe (Object KeyMap.empty) (fieldOf "input" item)
          , toolCallBlockIndex = indexField item
          , toolCallBlockExtras = Map.empty
          , toolCallBlockUnknownFields = Map.empty
          }
  where
    preferredCall = case viewToolCalls view of
      [call] -> Just call
      calls -> case fieldText "id" item of
        Just callId -> listToMaybeFirst (\call' -> toolCallId call' == Just callId) calls
        Nothing -> Nothing

-- | Build one tool-call chunk block from a streamed fragment.
toolCallChunkFromValue :: Value -> ContentBlock
toolCallChunkFromValue fragment =
  ToolCallChunkBlock
    ToolCallChunkContentBlock
      { toolCallChunkBlockId = toolCallId fragment
      , toolCallChunkBlockName = toolCallName fragment
      , toolCallChunkBlockArgs = fieldText "args" fragment
      , toolCallChunkBlockIndex = toolCallIndexOf fragment
      , toolCallChunkBlockExtras = Map.empty
      , toolCallChunkBlockUnknownFields = Map.empty
      }

-- | Build the block of an @input_json_delta@ item.
--
-- A chunk whose single fragment streams the arguments answers a tool-call
-- chunk of the fragment; any other item is the raw form of a call, so it
-- becomes a non-standard block.
inputJsonDeltaFromValue :: MessageView -> Value -> ContentBlock
inputJsonDeltaFromValue view item
  | viewIsChunk view
  , [fragment] <- viewToolCallChunks view =
      toolCallChunkFromValue fragment
  | otherwise = nonStandardFromValue item

-- | Build one non-standard block from an item the translator does not
-- interpret, lifting the index off the value.
nonStandardFromValue :: Value -> ContentBlock
nonStandardFromValue item =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = dropIndex item
      , nonStandardBlockId = fieldText "id" item
      , nonStandardBlockIndex = indexField item
      }

-- | Remove the index member of a JSON object.
dropIndex :: Value -> Value
dropIndex (Object fields) = Object (KeyMap.delete (Key.fromText "index") fields)
dropIndex value = value

-- | The first call whose identifier satisfies the test.
listToMaybeFirst :: (Value -> Bool) -> [Value] -> Maybe Value
listToMaybeFirst predicate calls = case filter predicate calls of
  (call : _) -> Just call
  [] -> Nothing

-- | Convert the items of a Converse input message to standard blocks.
convertFromConverseInput :: [Value] -> [ContentBlock]
convertFromConverseInput = concatMap inputBlockFromValue

-- | Convert one Converse input item to its blocks.
inputBlockFromValue :: Value -> [ContentBlock]
inputBlockFromValue value = case value of
  Object fields
    | KeyMap.size fields == 1
    , Just (String text) <- KeyMap.lookup (Key.fromText "text") fields
    , not (Text.null text) ->
        [plainTextBlock text]
    | Just document@Object {} <- KeyMap.lookup (Key.fromText "document") fields
    , Just format <- fieldText "format" document ->
        documentBlockFromValue value document format
    | Just image@Object {} <- KeyMap.lookup (Key.fromText "image") fields
    , Just format <- fieldText "format" image ->
        imageBlockFromValue value image format
    | otherwise -> [nonStandardFromValue value]
  _ -> [nonStandardFromValue value]

-- | Convert one Converse input document of the given format.
--
-- A PDF whose source carries byte data becomes a file block of the base64 of
-- the bytes and the @application/pdf@ MIME type, a TXT whose source carries
-- text data a plain-text block, and any other document a non-standard block,
-- following the Python input conversion.
documentBlockFromValue :: Value -> Value -> Text -> [ContentBlock]
documentBlockFromValue value document format = case format of
  "pdf"
    | Just bytes <- byteData document ->
        [ FileBlock
            FileContentBlock
              { fileBlockFileId = Nothing
              , fileBlockMimeType = Just "application/pdf"
              , fileBlockUrl = Nothing
              , fileBlockBase64 = Just bytes
              , fileBlockId = Nothing
              , fileBlockIndex = Nothing
              , fileBlockExtras = documentExtras
              , fileBlockUnknownFields = Map.empty
              }
        ]
  "txt"
    | Just textValue <- fieldOf "source" document >>= fieldText "text" ->
        [ TextPlainBlock
            PlainTextContentBlock
              { plainTextBlockText = Just textValue
              , plainTextBlockTitle = fieldText "title" document
              , plainTextBlockContext = Nothing
              , plainTextBlockFileId = Nothing
              , plainTextBlockUrl = Nothing
              , plainTextBlockBase64 = Nothing
              , plainTextBlockId = Nothing
              , plainTextBlockIndex = Nothing
              , plainTextBlockExtras = documentExtras
              , plainTextBlockUnknownFields = Map.empty
              }
        ]
  _ -> [nonStandardFromValue value]
  where
    documentExtras = populateExtras ["format", "source"] document

-- | Convert one Converse input image of the given format.
--
-- An image whose source carries byte data becomes an image block of the
-- base64 of the bytes and the @image@/<format>@ MIME type, and any other
-- image a non-standard block, following the Python input conversion.
imageBlockFromValue :: Value -> Value -> Text -> [ContentBlock]
imageBlockFromValue value image format = case byteData image of
  Just bytes ->
    [ ImageBlock
        ImageContentBlock
          { imageBlockFileId = Nothing
          , imageBlockMimeType = Just ("image/" <> format)
          , imageBlockUrl = Nothing
          , imageBlockBase64 = Just bytes
          , imageBlockId = Nothing
          , imageBlockIndex = Nothing
          , imageBlockExtras = imageExtras
          , imageBlockUnknownFields = Map.empty
          }
    ]
  Nothing -> [nonStandardFromValue value]
  where
    imageExtras = populateExtras ["format", "source"] image

-- | The base64 text of the byte data of a document or an image source.
byteData :: Value -> Maybe Text
byteData objectValue = case sourceOf objectValue of
  Just source -> case fieldOf "bytes" source of
    Just (String bytes) -> Just (encodeBase64 bytes)
    _ -> Nothing
  Nothing -> Nothing

-- | Read the @source@ member of a document or an image.
sourceOf :: Value -> Maybe Value
sourceOf objectValue = case fieldOf "source" objectValue of
  Just source@Object {} -> Just source
  _ -> Nothing

-- | Read a member of a JSON object, when the object carries one.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Read a field of a JSON object, when its value is text.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = case fieldOf key value of
  Just (String text) -> Just text
  _ -> Nothing

-- | Read the index field of a JSON block object.
indexField :: Value -> Maybe BlockIndex
indexField (Object fields) =
  case KeyMap.lookup (Key.fromText "index") fields of
    Just (String text) -> Just (BlockIndexText text)
    Just (Number n) -> Just (BlockIndexInt (truncate n))
    _ -> Nothing
indexField _ = Nothing

-- | Read a text, when it is not empty.
nonEmpty :: Maybe Text -> Maybe Text
nonEmpty (Just text) | not (Text.null text) = Just text
nonEmpty _ = Nothing

-- | Whether a JSON value is an object.
isObject :: Value -> Bool
isObject (Object _) = True
isObject _ = False

-- | Encode a text as base64, the RFC 4648 alphabet with @=@ padding.
encodeBase64 :: Text -> Text
encodeBase64 value = Text.pack (go octets)
  where
    octets = map fromEnum (Text.unpack value)
    go [] = []
    go [a] = [encodeChar (a `shiftR` 2), encodeChar ((a .&. 3) `shiftL` 4), '=', '=']
    go [a, b] =
      [ encodeChar (a `shiftR` 2)
      , encodeChar (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
      , encodeChar ((b .&. 15) `shiftL` 2)
      , '='
      ]
    go (a : b : c : rest) =
      encodeChar (a `shiftR` 2)
        : encodeChar (((a .&. 3) `shiftL` 4) .|. (b `shiftR` 4))
        : encodeChar (((b .&. 15) `shiftL` 2) .|. (c `shiftR` 6))
        : encodeChar (c .&. 63)
        : go rest
    encodeChar index = base64Alphabet !! index
    base64Alphabet =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
