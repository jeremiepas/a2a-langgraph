-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The plain generation result type and its chunk, with their LangChain
-- serialization identity.
--
-- This module ports @libs/core/langchain_core/outputs/generation.py@ of
-- @langchain-core@ 1.8.6. A 'Generation' is the string-in, string-out result
-- of a text model; a 'GenerationChunk' is one piece of such a result and can be
-- concatenated with the others.
module LangChain.Core.Outputs.Generation
  ( Generation (..)
  -- ^ A single text generation result.
  , GenerationChunk (..)
  -- ^ One piece of a generation, concatenated with the other pieces.
  , generationToJson
  -- ^ Write a generation in its Python JSON form.
  , generationFromJson
  -- ^ Read a generation from its Python JSON form.
  , generationChunkToJson
  -- ^ Write a generation chunk in its Python JSON form.
  , generationChunkFromJson
  -- ^ Read a generation chunk from its Python JSON form.
  , mergeGenerationInfo
  -- ^ Merge two generation information maps.
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCSerializable (..)
  , LoadError (..)
  , lcFieldsFromEnvelope
  , loadedObjectValue
  )

-- | A single text generation result.
--
-- A generation carries the generated text and the raw information the provider
-- attached to it, such as a finish reason or token log probabilities. The
-- information map is absent when the provider supplied none.
data Generation = Generation
  { generationText :: !Text
  -- ^ The generated text.
  , generationInfo :: !(Maybe (Map Text Value))
  -- ^ The raw provider information, if any.
  }
  deriving stock (Eq, Show)

-- | One piece of a generation, concatenated with the other pieces.
--
-- Concatenating two chunks appends their texts and merges their information
-- maps with 'mergeGenerationInfo', as the Python @GenerationChunk.__add__@
-- does with @merge_dicts@.
data GenerationChunk = GenerationChunk
  { generationChunkText :: !Text
  -- ^ The text of this piece.
  , generationChunkInfo :: !(Maybe (Map Text Value))
  -- ^ The raw provider information of this piece, if any.
  }
  deriving stock (Eq, Show)

-- | Concatenate two generation chunks.
--
-- The text of the result is the two texts in order and its information map is
-- the merge of the two maps, so concatenating @Hel@ and @lo@ gives @Hello@.
instance Semigroup GenerationChunk where
  left <> right =
    GenerationChunk
      (generationChunkText left <> generationChunkText right)
      (mergeGenerationInfo (generationChunkInfo left) (generationChunkInfo right))

-- | Merge two generation information maps.
--
-- The rules are those of @mergeDicts@ in @a2a-langgraph-core-messages@: a key
-- that is absent on one side is taken from the other side, two text values
-- concatenate, two integers add, and any other key takes the right value. A
-- left @null@ is replaced by the right value and a right @null@ is ignored,
-- following the Python @merge_dicts@. Two absent or empty maps merge to
-- 'Nothing', as the Python constructor stores @None@ rather than an empty map.
mergeGenerationInfo ::
  Maybe (Map Text Value) ->
  Maybe (Map Text Value) ->
  Maybe (Map Text Value)
mergeGenerationInfo left right
  | Map.null merged = Nothing
  | otherwise = Just merged
  where
    merged = Map.unionWith mergeValue (maybe Map.empty id left) (maybe Map.empty id right)

-- | Merge one value pair inside a generation information map.
mergeValue :: Value -> Value -> Value
mergeValue left right = case (left, right) of
  (Null, _) -> right
  (_, Null) -> left
  (String leftText, String rightText) -> String (leftText <> rightText)
  (Number leftNumber, Number rightNumber) -> Number (leftNumber + rightNumber)
  _ -> right

-- | Write a generation in its Python JSON form.
--
-- The text is always written, the @type@ literal is written because it is
-- truthy, and @generation_info@ is written only when it is present, following
-- @_is_field_useful@.
generationToJson :: Generation -> Value
generationToJson generation =
  object
    ( [ "text" .= generationText generation
      , "type" .= ("Generation" :: Text)
      ]
        <> maybe [] (\info -> ["generation_info" .= info]) (generationInfo generation)
    )

-- | Read a generation from its Python JSON form.
generationFromJson :: Value -> Either LoadError Generation
generationFromJson (Object fields) = do
  text <- requireText "text" fields
  info <- objectInfo fields
  Right (Generation text info)
generationFromJson _ = Left (LCInvalidShape "Generation")

-- | Write a generation chunk in its Python JSON form.
generationChunkToJson :: GenerationChunk -> Value
generationChunkToJson chunk =
  object
    ( [ "text" .= generationChunkText chunk
      , "type" .= ("GenerationChunk" :: Text)
      ]
        <> maybe
          []
          (\info -> ["generation_info" .= info])
          (generationChunkInfo chunk)
    )

-- | Read a generation chunk from its Python JSON form.
generationChunkFromJson :: Value -> Either LoadError GenerationChunk
generationChunkFromJson (Object fields) = do
  text <- requireText "text" fields
  info <- objectInfo fields
  Right (GenerationChunk text info)
generationChunkFromJson _ = Left (LCInvalidShape "GenerationChunk")

-- | Read a required text member of a JSON object.
requireText :: Text -> KeyMap.KeyMap Value -> Either LoadError Text
requireText name fields = case KeyMap.lookup (Key.fromText name) fields of
  Just (String text) -> Right text
  _ -> Left (LCInvalidShape name)

-- | Read the optional @generation_info@ map of a JSON object.
objectInfo :: KeyMap.KeyMap Value -> Either LoadError (Maybe (Map Text Value))
objectInfo fields = case KeyMap.lookup "generation_info" fields of
  Nothing -> Right Nothing
  Just Null -> Right Nothing
  Just (Object values) ->
    Right
      ( Just
          ( Map.fromList
              [ (Key.toText key, value)
              | (key, value) <- KeyMap.toList values
              ]
          )
      )
  Just _ -> Left (LCInvalidShape "generation_info")

-- | The LangChain identifier of a plain generation.
instance LCSerializable Generation where
  lcId _ = ["langchain_core", "outputs", "generation", "Generation"]
  lcIsSerializable _ = True
  lcToKwargs generation = lcFieldsFromEnvelope (generationToJson generation)
  lcFromKwargs kwargs = generationFromJson (loadedObjectValue kwargs)

-- | The LangChain identifier of a plain generation chunk.
instance LCSerializable GenerationChunk where
  lcId _ = ["langchain_core", "outputs", "generation", "GenerationChunk"]
  lcIsSerializable _ = True
  lcToKwargs chunk = lcFieldsFromEnvelope (generationChunkToJson chunk)
  lcFromKwargs kwargs = generationChunkFromJson (loadedObjectValue kwargs)
