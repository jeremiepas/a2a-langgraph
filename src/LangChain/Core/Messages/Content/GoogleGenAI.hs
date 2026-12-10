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
  ) where

import Data.Aeson (Value (..), fromJSON, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import LangChain.Core.Messages.Content (Citation (..))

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
