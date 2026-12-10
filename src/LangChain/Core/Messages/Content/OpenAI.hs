-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The OpenAI content-block translator.
--
-- Translates OpenAI Chat Completions and Responses content into standard
-- blocks, and converts standard blocks back to the two request formats.
--
-- This module holds the Chat Completions translation, its chunk twin and the
-- OpenAI input conversion: a Chat Completions message follows the Python
-- @_convert_to_v1_from_chat_completions@, which appends the refusal read from
-- the additional arguments between the content blocks and the tool calls, and
-- the input conversion follows @_convert_to_v1_from_openai_input@, which
-- reads the request blocks of a message and turns an @input_audio@ item into
-- an audio block and a @file@ item into a file block. Every translation is a
-- pure function of the view, so the source content is never changed.
module LangChain.Core.Messages.Content.OpenAI
  ( openAITranslator
  , convertFromOpenAIInput
  , splitResponsesReasoning
  , reasoningSummaryIndex
  ) where

import Data.Aeson (Value (..), fromJSON)
import qualified Data.ByteString as ByteString
import qualified Data.Text.Encoding as Text.Encoding
import Data.Word (Word8)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
  ( AudioContentBlock (..)
  , BlockIndex (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , InvalidToolCallContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , TextContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  , contentBlockFromValue
  )
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  , nonStandardBlock
  , toolCallArgs
  , toolCallFragment
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  , viewContentBlocks
  )

-- | The translator of the OpenAI provider.
--
-- The two translations share the same list of blocks: a Chat Completions
-- chunk answers the same block kinds as its whole message, which is how the
-- Python translation reads a stream.
openAITranslator :: Translator
openAITranslator = Translator
  { translateMessage = chatCompletionsMessage
  , translateChunk = chatCompletionsChunk
  }

-- | Translate a whole Chat Completions message into its standard blocks.
--
-- A text content becomes one text block when it is not empty, a block list
-- keeps its blocks with unknown kinds wrapped as non-standard, the refusal of
-- the additional arguments becomes one refusal block, and the message tool
-- calls, valid or invalid, each become their own block. A message the
-- translator does handle always answers a list, so the caller never falls
-- back on the OpenAI provider.
chatCompletionsMessage :: MessageView -> Maybe [ContentBlock]
chatCompletionsMessage view =
  Just
    ( contentBlocks view
        <> maybe [] pure (refusalBlock view)
        <> map toolCallBlock (viewToolCalls view)
        <> map invalidToolCallBlock (viewInvalidToolCalls view)
    )

-- | Translate the content of a Chat Completions chunk.
--
-- A chunk answers the same block kinds as its whole message, except the
-- streamed tool-call fragments become tool-call chunk blocks instead of whole
-- calls.
chatCompletionsChunk :: MessageView -> Maybe [ContentBlock]
chatCompletionsChunk view =
  Just
    ( contentBlocks view
        <> maybe [] pure (refusalBlock view)
        <> map toolCallChunkBlock (viewToolCallChunks view)
        <> map invalidToolCallBlock (viewInvalidToolCalls view)
    )

-- | The content blocks of the view.
--
-- An empty text content produces no block, a non-empty text content one text
-- block, and a list content one block per item, with unknown kinds wrapped as
-- non-standard blocks, following the Python translation.
contentBlocks :: MessageView -> [ContentBlock]
contentBlocks view = case viewContent view of
  String text
    | Text.null text -> []
    | otherwise -> [plainTextBlock text]
  _ -> map contentBlockFromValue (viewContentBlocks view)

-- | Build one text block of its text, with no annotations and no extras.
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

-- | The refusal block of the additional arguments, when they carry one.
--
-- An additional argument whose @refusal@ is a non-empty text becomes one
-- refusal block, as the Python translation reads it.
refusalBlock :: MessageView -> Maybe ContentBlock
refusalBlock view = case Map.lookup "refusal" (viewAdditionalKwargs view) of
  Just (String refusal)
    | not (Text.null refusal) ->
        Just
          ( RefusalBlock
              RefusalContentBlock
                { refusalBlockRefusal = refusal
                , refusalBlockId = Nothing
                , refusalBlockIndex = Nothing
                , refusalBlockExtras = Map.empty
                , refusalBlockUnknownFields = Map.empty
                }
          )
  _ -> Nothing

-- | Build one tool-call block from its Python dictionary.
toolCallBlock :: Value -> ContentBlock
toolCallBlock call =
  ToolCallBlock
    ToolCallContentBlock
      { toolCallBlockId = toolCallId call
      , toolCallBlockName = fromMaybe "" (toolCallName call)
      , toolCallBlockArgs = toolCallArgs call
      , toolCallBlockIndex = toolCallIndexOf call
      , toolCallBlockExtras = Map.empty
      , toolCallBlockUnknownFields = Map.empty
      }

-- | Build one tool-call chunk block from its Python dictionary.
toolCallChunkBlock :: Value -> ContentBlock
toolCallChunkBlock fragment =
  ToolCallChunkBlock
    ToolCallChunkContentBlock
      { toolCallChunkBlockId = toolCallId fragment
      , toolCallChunkBlockName = toolCallName fragment
      , toolCallChunkBlockArgs = toolCallFragment fragment
      , toolCallChunkBlockIndex = toolCallIndexOf fragment
      , toolCallChunkBlockExtras = Map.empty
      , toolCallChunkBlockUnknownFields = Map.empty
      }

-- | Build one invalid-tool-call block from its Python dictionary.
invalidToolCallBlock :: Value -> ContentBlock
invalidToolCallBlock call =
  InvalidToolCallBlock
    InvalidToolCallContentBlock
      { invalidToolCallBlockId = fieldText "id" call
      , invalidToolCallBlockName = fieldText "name" call
      , invalidToolCallBlockArgs = fieldText "args" call
      , invalidToolCallBlockError = fieldText "error" call
      , invalidToolCallBlockIndex = indexField call
      , invalidToolCallBlockExtras = Map.empty
      , invalidToolCallBlockUnknownFields = Map.empty
      }

-- | Convert the OpenAI input message objects to standard blocks.
--
-- Every message contributes the blocks of its @content@: a text content one
-- text block, and a list content its items, where a @text@ item becomes a
-- text block, an @image_url@ item an image block of the URL, an
-- @input_audio@ item an audio block of the @audio/<format>@ MIME type, a
-- @file@ item a file block, and any other item the standard block of its
-- @type@ when the message layer knows the kind and a non-standard wrapper
-- otherwise, following the Python input conversion.
convertFromOpenAIInput :: [Value] -> [ContentBlock]
convertFromOpenAIInput = concatMap inputMessageBlocks
  where
    inputMessageBlocks message = case fieldOf "content" message of
      Just (String text)
        | Text.null text -> []
        | otherwise -> [plainTextBlock text]
      Just (Array items) -> concatMap inputBlock (toList items)
      _ -> []

-- | Convert one OpenAI input item to its blocks.
--
-- The four OpenAI request kinds map onto the standard arms and any other item
-- keeps its type, wrapped as a non-standard block when the message layer does
-- not know the kind.
inputBlock :: Value -> [ContentBlock]
inputBlock value
  | blockTypeIs "text" value =
      case fieldText "text" value of
        Just text -> [plainTextBlock text]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "image_url" value =
      case fieldOf "image_url" value >>= fieldText "url" of
        Just url -> [imageBlock Nothing (Just url)]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "input_audio" value =
      case fieldOf "input_audio" value of
        Just audioObject ->
          case (fieldText "data" audioObject, fieldText "format" audioObject) of
            (Just dataValue, Just format) -> [audioBlock (Just dataValue) (Just ("audio/" <> format))]
            _ -> [nonStandardBlock value]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "file" value =
      case fieldOf "file" value of
        Just fileObject ->
          let fileData = fieldText "file_data" fileObject
              fileId = fieldText "file_id" fileObject
           in case (fileData, fileId, fieldText "filename" fileObject) of
                (Just dataValue, _, Just filename) ->
                  [ FileBlock
                      FileContentBlock
                        { fileBlockFileId = Nothing
                        , fileBlockMimeType = fileMimeType filename
                        , fileBlockUrl = Nothing
                        , fileBlockBase64 = Just dataValue
                        , fileBlockId = Nothing
                        , fileBlockIndex = Nothing
                        , fileBlockExtras = Map.empty
                        , fileBlockUnknownFields = Map.empty
                        }
                  ]
                (_, Just fileIdValue, _) -> [imageBlock (Just fileIdValue) Nothing]
                _ -> [nonStandardBlock value]
        Nothing -> [nonStandardBlock value]
  | otherwise = [contentBlockFromValue value]

-- | Split one Responses reasoning item into one reasoning block per summary part.
--
-- Follows the Python @_explode_reasoning@: an item with no @summary@ field
-- passes through as a block of its own; an item with an empty summary gives
-- one block without text; otherwise each summary part gives a block carrying
-- the part's @text@. The fields other than @type@, @reasoning@, @id@, @index@
-- and @summary@ go to the extras of the first block. When the item has an
-- @index@, the block index is 'reasoningSummaryIndex' of that index and the
-- position of the summary part.
splitResponsesReasoning :: Value -> [ContentBlock]
splitResponsesReasoning item = case fieldOf "summary" item of
  Nothing -> [contentBlockFromValue item]
  Just summary -> case summaryParts summary of
    [] -> [reasoningFor Nothing 0 firstExtras]
    parts ->
      [ reasoningFor (Just (partText part)) position (if position == 0 then firstExtras else Map.empty)
      | (position, part) <- zip [0 ..] parts
      ]
  where
    summaryParts (Array parts) = toList parts
    summaryParts _ = []
    partText part = fromMaybe "" (fieldText "text" part)
    firstExtras = case item of
      Object fields ->
        Map.fromList
          [ (Key.toText key, value)
          | (key, value) <- KeyMap.toList fields
          , Key.toText key `notElem` ["type", "reasoning", "id", "index", "summary"]
          ]
      _ -> Map.empty
    reasoningFor text position extras =
      ReasoningBlock
        ReasoningContentBlock
          { reasoningBlockReasoning = text
          , reasoningBlockId = fieldText "id" item
          , reasoningBlockIndex = fmap (BlockIndexText . (`reasoningSummaryIndex` position)) (indexField item)
          , reasoningBlockExtras = extras
          , reasoningBlockUnknownFields = Map.empty
          }

-- | The stable index of a reasoning block split from a Responses item.
--
-- The result is @lc_rs_@ followed by the lowercase hex of the UTF-8 bytes of
-- @"<index>_<summary index>"@, so index 1 with summary part 0 gives
-- @lc_rs_315f30@.
reasoningSummaryIndex :: BlockIndex -> Int -> Text
reasoningSummaryIndex index summaryIndex =
  "lc_rs_" <> Text.concat (map hexByte (ByteString.unpack (Text.Encoding.encodeUtf8 label)))
  where
    label = indexText <> "_" <> Text.pack (show summaryIndex)
    indexText = case index of
      BlockIndexInt n -> Text.pack (show n)
      BlockIndexText t -> t

-- | Two lowercase hexadecimal digits of a byte.
hexByte :: Word8 -> Text
hexByte byte = Text.pack [digit (fromIntegral byte `div` 16), digit (fromIntegral byte `mod` 16)]
  where
    digit :: Int -> Char
    digit n = "0123456789abcdef" !! n

-- | Build an image block from its file identifier or its URL.
imageBlock :: Maybe Text -> Maybe Text -> ContentBlock
imageBlock fileId url =
  ImageBlock
    ImageContentBlock
      { imageBlockFileId = fileId
      , imageBlockMimeType = Nothing
      , imageBlockUrl = url
      , imageBlockBase64 = Nothing
      , imageBlockId = Nothing
      , imageBlockIndex = Nothing
      , imageBlockExtras = Map.empty
      , imageBlockUnknownFields = Map.empty
      }

-- | Build an audio block from its base64 data and its MIME type.
audioBlock :: Maybe Text -> Maybe Text -> ContentBlock
audioBlock base64 mimeType =
  AudioBlock
    AudioContentBlock
      { audioBlockFileId = Nothing
      , audioBlockMimeType = mimeType
      , audioBlockUrl = Nothing
      , audioBlockBase64 = base64
      , audioBlockId = Nothing
      , audioBlockIndex = Nothing
      , audioBlockExtras = Map.empty
      , audioBlockUnknownFields = Map.empty
      }

-- | The MIME type of a file named by its filename.
fileMimeType :: Text -> Maybe Text
fileMimeType filename
  | Text.null extension = Nothing
  | otherwise = Map.lookup extension mimeTypes
  where
    extension =
      let (before, lastDot) = Text.breakOnEnd "." (Text.toLower filename)
       in if Text.null before then "" else Text.drop 1 lastDot
    mimeTypes =
      Map.fromList
        [ ("pdf", "application/pdf")
        , ("txt", "text/plain")
        , ("md", "text/plain")
        , ("html", "text/html")
        , ("wav", "audio/wav")
        , ("mp3", "audio/mpeg")
        , ("png", "image/png")
        , ("jpg", "image/jpeg")
        , ("jpeg", "image/jpeg")
        , ("gif", "image/gif")
        ]

-- | Whether a JSON object names the given block type.
blockTypeIs :: Text -> Value -> Bool
blockTypeIs expected value = fieldText "type" value == Just expected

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
indexField value = case fieldOf "index" value of
  Just (String text) -> Just (BlockIndexText text)
  Just number@Number {} -> blockIndexFromNumber number
  _ -> Nothing

-- | Read an integral index from a JSON number.
blockIndexFromNumber :: Value -> Maybe BlockIndex
blockIndexFromNumber value = case fromJSON value of
  Success intValue -> Just (BlockIndexInt intValue)
  Error _ -> Nothing
