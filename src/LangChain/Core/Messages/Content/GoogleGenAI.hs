-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google GenAI (Gemini) content-block translator.
--
-- Turns grounding metadata into citations and translates Gemini content,
-- tool calls, code execution and refusals into standard blocks.
module LangChain.Core.Messages.Content.GoogleGenAI
  ( genAITranslator
  , translateGroundingMetadataToCitations
  , translateGenAIStringContent
  , translateGenAIListContent
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), fromJSON, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , AudioContentBlock (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , InvalidToolCallContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallChunkContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , VideoContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  , contentBlockFromValue
  )
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  , toolCallArgs
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  )

-- | The translator of the Google GenAI provider, shared by Google Vertex AI.
--
-- A message or a chunk whose content is a text takes the string path, and every
-- other content takes the list path.
genAITranslator :: Translator
genAITranslator = Translator
  { translateMessage = translateGenAI
  , translateChunk = translateGenAI
  }

-- | Pick the string or the list translation from the shape of the content.
translateGenAI :: MessageView -> Maybe [ContentBlock]
translateGenAI view = case viewContent view of
  String _ -> translateGenAIStringContent view
  _ -> translateGenAIListContent view

-- | Translate the string content of a Google GenAI message to standard blocks.
--
-- A non-empty text gives a text block. Each tool call of the message whose
-- identifier is not empty gives a tool-call block, and when a tool-call chunk of
-- the message has the same identifier and an index the block takes the index
-- @lc_tc_<index>@, which keeps it apart from the indices of the other blocks.
-- The @audio@ entry of the additional arguments gives an audio block of MIME
-- type @audio/wav@; the entry is the raw bytes, which a JSON view carries as a
-- text of one character per byte, and a missing or empty entry gives no block.
-- The grounding metadata of the response metadata gives citations, attached to
-- the first text block only. A refusal block ends the list when the finish
-- reason is @SAFETY@, @PROHIBITED_CONTENT@ or @BLOCKLIST@ or the prompt
-- feedback names a block reason. A list content gives 'Nothing' here, because only
-- the string content path is translated by this function.
translateGenAIStringContent :: MessageView -> Maybe [ContentBlock]
translateGenAIStringContent view = case viewContent view of
  String content ->
    Just
      ( withRefusal
          view
          ( withCitations
              view
              (textBlocks content <> missingToolCalls view [] <> audioBlocks view)
          )
      )
  _ -> Nothing
  where
    textBlocks content
      | Text.null content = []
      | otherwise = [TextBlock (TextContentBlock content [] Nothing Nothing Map.empty)]

-- | Translate the list content of a Google GenAI message to standard blocks.
--
-- Each item of the list gives exactly one block: an @image_url@ data URI or a
-- raw base64 text gives an image block (the MIME type of a raw base64 text is
-- not guessed), @function_call@ a tool call, @file_data@ a file block with its
-- URL, @thinking@ a reasoning block with the signature in its extras,
-- @executable_code@ a server tool call named @code_interpreter@,
-- @code_execution_result@ a server tool result whose status is @success@ when
-- the outcome is @1@ and @error@ otherwise, a known block the block itself, a
-- text item a text block, and anything else a non-standard block. The @index@
-- of an item is copied onto its block when the block has none, and no index is
-- ever invented. The grounding citations go on the first text block, then the
-- audio block of the additional arguments and the tool calls of the message
-- that no block of the content already carries follow, then a refusal block
-- when the response metadata reports a blocked answer. A string content gives
-- 'Nothing' here; 'translateGenAIStringContent' translates it.
translateGenAIListContent :: MessageView -> Maybe [ContentBlock]
translateGenAIListContent view = case viewContent view of
  Array items ->
    let blocks = map convertItem (Vector.toList items)
        presentIds =
          [callId | ToolCallBlock call <- blocks, Just callId <- [toolCallBlockId call]]
     in Just
          ( withRefusal
              view
              ( withCitations
                  view
                  (blocks <> audioBlocks view <> missingToolCalls view presentIds)
              )
          )
  _ -> Nothing

-- | Convert one item of a list content and copy its index onto the block.
convertItem :: Value -> ContentBlock
convertItem item = case item of
  String text ->
    TextBlock (TextContentBlock text [] Nothing Nothing Map.empty)
  Object _ -> maybe id setIndexIfAbsent (indexOf item) (convertObject item)
  _ -> wrapNonStandard item
  where
    indexOf = toolCallIndexOf

-- | Read a text member of a JSON object.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = case fieldOf key value of
  Just (String text) -> Just text
  _ -> Nothing

-- | Convert one JSON object item of a list content, without its index.
convertObject :: Value -> ContentBlock
convertObject item = case fieldText "type" item of
  Just "image_url" -> imageFromUrl
  Just "function_call" ->
    ToolCallBlock
      ToolCallContentBlock
        { toolCallBlockId = Just (fromMaybe "" (fieldText "id" item))
        , toolCallBlockName = fromMaybe "" (toolCallName item)
        , toolCallBlockArgs = toolCallArgs item
        , toolCallBlockIndex = Nothing
        , toolCallBlockExtras = Map.empty
        , toolCallBlockUnknownFields = Map.empty
        }
  Just "file_data" ->
    FileBlock
      FileContentBlock
        { fileBlockFileId = Nothing
        , fileBlockMimeType = truthyText "mime_type" item
        , fileBlockUrl = Just (fromMaybe "" (fieldText "file_uri" item))
        , fileBlockBase64 = Nothing
        , fileBlockId = Nothing
        , fileBlockIndex = Nothing
        , fileBlockExtras = Map.empty
        , fileBlockUnknownFields = Map.empty
        }
  Just "thinking" ->
    ReasoningBlock
      ReasoningContentBlock
        { reasoningBlockReasoning = Just (fromMaybe "" (fieldText "thinking" item))
        , reasoningBlockId = Nothing
        , reasoningBlockIndex = Nothing
        , reasoningBlockExtras = case truthyText "signature" item of
            Just signature -> Map.singleton "signature" (String signature)
            Nothing -> Map.empty
        , reasoningBlockUnknownFields = Map.empty
        }
  Just "executable_code" ->
    ServerToolCallBlock
      ServerToolCallContentBlock
        { serverToolCallBlockId = fromMaybe "" (fieldText "id" item)
        , serverToolCallBlockName = "code_interpreter"
        , serverToolCallBlockArgs =
            Object
              ( KeyMap.fromList
                  [ ("code", fromMaybe (String "") (fieldOf "executable_code" item))
                  , ("language", fromMaybe (String "python") (fieldOf "language" item))
                  ]
              )
        , serverToolCallBlockIndex = Nothing
        , serverToolCallBlockExtras = Map.empty
        , serverToolCallBlockUnknownFields = Map.empty
        }
  Just "code_execution_result" ->
    let outcome = fromMaybe (Number 1) (fieldOf "outcome" item)
     in ServerToolResultBlock
          ServerToolResultContentBlock
            { serverToolResultBlockId = Nothing
            , serverToolResultBlockToolCallId = fromMaybe "" (fieldText "tool_call_id" item)
            , serverToolResultBlockStatus =
                if outcome == Number 1 then ServerToolStatusSuccess else ServerToolStatusError
            , serverToolResultBlockOutput =
                Just (fromMaybe (String "") (fieldOf "code_execution_result" item))
            , serverToolResultBlockIndex = Nothing
            , serverToolResultBlockExtras =
                Map.fromList
                  ( ("block_type", String "code_execution_result")
                      : [("outcome", outcome) | outcome /= Null]
                  )
            , serverToolResultBlockUnknownFields = Map.empty
            }
  Just "text" -> contentBlockFromValue item
  Just kind
    | kind /= "non_standard"
    , Just known <- knownBlock ->
        known
  _ -> wrapNonStandard item
  where
    knownBlock = case contentBlockFromValue item of
      NonStandardBlock _ -> Nothing
      block -> Just block
    imageFromUrl =
      let url = fromMaybe "" (fieldOf "image_url" item >>= fieldText "url")
       in case parseDataUri url of
            Just (mime, dat) -> image (Just mime) dat
            Nothing
              | not (Text.null url)
              , Right _ <- Base64.decode (Text.encodeUtf8 url) ->
                  image Nothing url
            _ -> wrapNonStandard item
    image mime dat =
      ImageBlock
        ImageContentBlock
          { imageBlockFileId = Nothing
          , imageBlockMimeType = mime
          , imageBlockUrl = Nothing
          , imageBlockBase64 = Just dat
          , imageBlockId = Nothing
          , imageBlockIndex = Nothing
          , imageBlockExtras = Map.empty
          , imageBlockUnknownFields = Map.empty
          }

-- | Split @data:<mime>;base64,<data>@ into the MIME type and the data.
parseDataUri :: Text -> Maybe (Text, Text)
parseDataUri url = do
  rest <- Text.stripPrefix "data:" url
  let (mime, afterMime) = Text.breakOn ";" rest
  payload <- Text.stripPrefix ";base64," afterMime
  if Text.null mime || Text.null payload then Nothing else Just (mime, payload)

-- | Wrap an item no rule understood as a non-standard block.
--
-- The wrapper carries no identifier and no index of its own; the index of the
-- item is copied by the caller.
wrapNonStandard :: Value -> ContentBlock
wrapNonStandard item =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = item
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = Nothing
      }

-- | Set the index of a block when it has none, as Python's @setdefault@.
setIndexIfAbsent :: BlockIndex -> ContentBlock -> ContentBlock
setIndexIfAbsent index block = case block of
  TextBlock b -> TextBlock b {textBlockIndex = textBlockIndex b <|> new}
  ReasoningBlock b -> ReasoningBlock b {reasoningBlockIndex = reasoningBlockIndex b <|> new}
  RefusalBlock b -> RefusalBlock b {refusalBlockIndex = refusalBlockIndex b <|> new}
  ToolCallBlock b -> ToolCallBlock b {toolCallBlockIndex = toolCallBlockIndex b <|> new}
  ToolCallChunkBlock b ->
    ToolCallChunkBlock b {toolCallChunkBlockIndex = toolCallChunkBlockIndex b <|> new}
  InvalidToolCallBlock b ->
    InvalidToolCallBlock b {invalidToolCallBlockIndex = invalidToolCallBlockIndex b <|> new}
  ServerToolCallBlock b ->
    ServerToolCallBlock b {serverToolCallBlockIndex = serverToolCallBlockIndex b <|> new}
  ServerToolCallChunkBlock b ->
    ServerToolCallChunkBlock
      b {serverToolCallChunkBlockIndex = serverToolCallChunkBlockIndex b <|> new}
  ServerToolResultBlock b ->
    ServerToolResultBlock b {serverToolResultBlockIndex = serverToolResultBlockIndex b <|> new}
  ImageBlock b -> ImageBlock b {imageBlockIndex = imageBlockIndex b <|> new}
  AudioBlock b -> AudioBlock b {audioBlockIndex = audioBlockIndex b <|> new}
  FileBlock b -> FileBlock b {fileBlockIndex = fileBlockIndex b <|> new}
  TextPlainBlock b -> TextPlainBlock b {plainTextBlockIndex = plainTextBlockIndex b <|> new}
  VideoBlock b -> VideoBlock b {videoBlockIndex = videoBlockIndex b <|> new}
  NonStandardBlock b -> NonStandardBlock b {nonStandardBlockIndex = nonStandardBlockIndex b <|> new}
  where
    new = Just index

-- | The tool calls of the message that the given identifiers do not cover.
--
-- A call takes the index @lc_tc_<index>@ of the tool-call chunk with the same
-- identifier, which keeps it apart from the indices of the other blocks.
missingToolCalls :: MessageView -> [Text] -> [ContentBlock]
missingToolCalls view presentIds =
  [ ToolCallBlock
      ToolCallContentBlock
        { toolCallBlockId = Just callId
        , toolCallBlockName = fromMaybe "" (toolCallName call)
        , toolCallBlockArgs = toolCallArgs call
        , toolCallBlockIndex = Map.lookup callId indices
        , toolCallBlockExtras = Map.empty
        , toolCallBlockUnknownFields = Map.empty
        }
  | call <- viewToolCalls view
  , Just callId <- [toolCallId call]
  , not (Text.null callId)
  , callId `notElem` presentIds
  ]
  where
    indices =
      Map.fromList
        [ (callId, BlockIndexText ("lc_tc_" <> renderIndex index))
        | chunk <- viewToolCallChunks view
        , Just callId <- [toolCallId chunk]
        , not (Text.null callId)
        , Just index <- [toolCallIndexOf chunk]
        ]
    renderIndex (BlockIndexInt number) = Text.pack (show number)
    renderIndex (BlockIndexText text) = text

-- | The audio block of the @audio@ additional argument, when there is one.
audioBlocks :: MessageView -> [ContentBlock]
audioBlocks view = case Map.lookup "audio" (viewAdditionalKwargs view) of
  Just (String audio) | not (Text.null audio) ->
    [ AudioBlock
        AudioContentBlock
          { audioBlockFileId = Nothing
          , audioBlockMimeType = Just "audio/wav"
          , audioBlockUrl = Nothing
          , audioBlockBase64 =
              Just (Text.decodeLatin1 (Base64.encode (BS8.pack (Text.unpack audio))))
          , audioBlockId = Nothing
          , audioBlockIndex = Nothing
          , audioBlockExtras = Map.empty
          , audioBlockUnknownFields = Map.empty
          }
    ]
  _ -> []

-- | Append a refusal block when the response metadata reports a blocked answer.
--
-- The answer is blocked when the finish reason is @SAFETY@,
-- @PROHIBITED_CONTENT@ or @BLOCKLIST@, or when the prompt feedback names a
-- block reason other than @BLOCK_REASON_UNSPECIFIED@. The refusal text is the
-- finish message (empty when absent); the finish reason and the block reason,
-- when present, go in the extras of the block.
withRefusal :: MessageView -> [ContentBlock] -> [ContentBlock]
withRefusal view blocks
  | blocked = blocks <> [RefusalBlock refusal]
  | otherwise = blocks
  where
    metadata = Object (KeyMap.fromList [(Key.fromText k, v) | (k, v) <- Map.toList (viewResponseMetadata view)])
    finishReason = truthyText "finish_reason" metadata
    blockReason = case fieldOf "prompt_feedback" metadata of
      Just feedback -> case truthyText "block_reason" feedback of
        Just reason | reason /= "BLOCK_REASON_UNSPECIFIED" -> Just reason
        _ -> Nothing
      Nothing -> Nothing
    finishBlocked = maybe False (`elem` ["SAFETY", "PROHIBITED_CONTENT", "BLOCKLIST"]) finishReason
    blocked = finishBlocked || blockReason /= Nothing
    refusal =
      RefusalContentBlock
        { refusalBlockRefusal = fromMaybe "" (truthyText "finish_message" metadata)
        , refusalBlockId = Nothing
        , refusalBlockIndex = Nothing
        , refusalBlockExtras =
            Map.fromList
              ( [("finish_reason", String reason) | Just reason <- [finishReason]]
                  <> [("block_reason", String reason) | Just reason <- [blockReason]]
              )
        , refusalBlockUnknownFields = Map.empty
        }

-- | Put the grounding citations of the response metadata on the first text block.
withCitations :: MessageView -> [ContentBlock] -> [ContentBlock]
withCitations view blocks
  | null citations = blocks
  | otherwise = attach blocks
  where
    citations = case Map.lookup "grounding_metadata" (viewResponseMetadata view) of
      Just metadata -> translateGroundingMetadataToCitations metadata
      Nothing -> []
    attach [] = []
    attach (TextBlock block : rest) =
      TextBlock block {textBlockAnnotations = map CitationAnnotation citations} : rest
    attach (block : rest) = block : attach rest

-- | Translate Google AI grounding metadata to citations.
--
-- The metadata is the JSON object of the candidate's grounding metadata, with
-- the web search queries, the grounding chunks and the grounding supports. One
-- citation is produced for each grounding chunk a support references, in the
-- order of the supports and then of the referenced indices. The citation takes
-- the URL and title of the maps result when it has them and of the web result
-- otherwise, the start and end indices and the text of the support segment, and
-- the grounding information under @google_ai_metadata@ in its extras: the
-- search queries, the chunk index, the confidence scores (empty when absent)
-- and, for a maps result, the @place_id@. A chunk index beyond the chunks is
-- skipped, and an empty or non-object metadata yields no citation.
translateGroundingMetadataToCitations :: Value -> [Citation]
translateGroundingMetadataToCitations metadata =
  [ citationFor support chunkIndex chunk
  | support <- supports
  , chunkIndex <- chunkIndices support
  , chunkIndex >= 0
  , Just chunk <- [chunkAt chunkIndex]
  ]
  where
    chunks = arrayField "grounding_chunks" metadata
    supports = arrayField "grounding_supports" metadata
    queries = fromMaybe (Array Vector.empty) (fieldOf "web_search_queries" metadata)

    chunkAt chunkIndex = listToMaybe (drop chunkIndex chunks)

    chunkIndices support =
      mapMaybe intOf (arrayField "grounding_chunk_indices" support)

    citationFor support chunkIndex chunk =
      let segment = fromMaybe Null (fieldOf "segment" support)
          web = fromMaybe Null (fieldOf "web" chunk)
          maps = fromMaybe Null (fieldOf "maps" chunk)
          scores = case fieldOf "confidence_scores" support of
            Just scoreList@(Array items) | not (Vector.null items) -> scoreList
            _ -> Array Vector.empty
          placeId = case truthyText "placeId" maps of
            Just place -> [("place_id", String place)]
            Nothing -> []
          groundingInfo =
            Object
              ( KeyMap.fromList
                  ( [ ("web_search_queries", queries)
                    , ("grounding_chunk_index", toJSON chunkIndex)
                    , ("confidence_scores", scores)
                    ]
                      <> placeId
                  )
              )
       in Citation
            { citationId = Nothing
            , citationUrl = firstJust (truthyText "uri" maps) (truthyText "uri" web)
            , citationTitle = firstJust (truthyText "title" maps) (truthyText "title" web)
            , citationStartIndex = fieldOf "start_index" segment >>= intOf
            , citationEndIndex = fieldOf "end_index" segment >>= intOf
            , citationCitedText = case fieldOf "text" segment of
                Just (String text) -> Just text
                _ -> Nothing
            , citationExtras = Map.singleton "google_ai_metadata" groundingInfo
            }

-- | The first value that is present, as Python's @a or b@ on optional text.
firstJust :: Maybe a -> Maybe a -> Maybe a
firstJust (Just value) _ = Just value
firstJust Nothing other = other

-- | Read a member of a JSON object.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Read a member of a JSON object as the items of a JSON array.
arrayField :: Text -> Value -> [Value]
arrayField key value = case fieldOf key value of
  Just (Array items) -> Vector.toList items
  _ -> []

-- | Read a non-empty text member of a JSON object.
truthyText :: Text -> Value -> Maybe Text
truthyText key value = case fieldOf key value of
  Just (String text) | not (Text.null text) -> Just text
  _ -> Nothing

-- | Read a JSON number as an integer.
intOf :: Value -> Maybe Int
intOf value@(Number _) = case fromJSON value of
  Success number -> Just number
  Error _ -> Nothing
intOf _ = Nothing
