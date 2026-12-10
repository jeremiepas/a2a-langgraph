-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google GenAI (Gemini) content-block translator.
--
-- Turns grounding metadata into citations and translates Gemini content,
-- tool calls, code execution and refusals into standard blocks.
module LangChain.Core.Messages.Content.GoogleGenAI
  ( translateGroundingMetadataToCitations
  , translateGenAIStringContent
  ) where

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
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , toolCallArgs
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  )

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
-- the first text block only. A list content gives 'Nothing' here, because only
-- the string content path is translated by this function.
translateGenAIStringContent :: MessageView -> Maybe [ContentBlock]
translateGenAIStringContent view = case viewContent view of
  String content ->
    Just (withCitations (textBlocks content <> toolCallBlocks <> audioBlocks))
  _ -> Nothing
  where
    textBlocks content
      | Text.null content = []
      | otherwise = [TextBlock (TextContentBlock content [] Nothing Nothing Map.empty)]

    indices =
      Map.fromList
        [ (callId, BlockIndexText ("lc_tc_" <> renderIndex index))
        | chunk <- viewToolCallChunks view
        , Just callId <- [toolCallId chunk]
        , not (Text.null callId)
        , Just index <- [toolCallIndexOf chunk]
        ]

    toolCallBlocks =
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
      ]

    audioBlocks = case Map.lookup "audio" (viewAdditionalKwargs view) of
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

    citations = case Map.lookup "grounding_metadata" (viewResponseMetadata view) of
      Just metadata -> translateGroundingMetadataToCitations metadata
      Nothing -> []

    withCitations blocks
      | null citations = blocks
      | otherwise = attach blocks
    attach [] = []
    attach (TextBlock block : rest) =
      TextBlock block {textBlockAnnotations = map CitationAnnotation citations} : rest
    attach (block : rest) = block : attach rest

    renderIndex (BlockIndexInt number) = Text.pack (show number)
    renderIndex (BlockIndexText text) = text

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
