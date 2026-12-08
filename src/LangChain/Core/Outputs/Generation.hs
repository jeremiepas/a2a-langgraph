{-# OPTIONS_GHC -Wno-orphans #-}

-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The plain generation result type and its chunk.
--
-- This module ports @libs/core/langchain_core/outputs/generation.py@ of
-- @langchain-core@ 1.8.6. A 'Generation' is the string-in, string-out result
-- of a text model; a 'GenerationChunk' is one piece of such a result and can be
-- concatenated with the others.
module LangChain.Core.Outputs.Generation
  ( Generation (..)
  , GenerationChunk (..)
  , mergeGenerationInfo
  ) where

import Data.Aeson (Value (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Load.Serializable (LCSerializable (..))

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

-- | The LangChain identifier of a plain generation.
instance LCSerializable Generation where
  lcId _ = ["langchain", "schema", "output", "Generation"]
  lcIsSerializable _ = True

-- | The LangChain identifier of a plain generation chunk.
instance LCSerializable GenerationChunk where
  lcId _ = ["langchain", "schema", "output", "GenerationChunk"]
  lcIsSerializable _ = True
