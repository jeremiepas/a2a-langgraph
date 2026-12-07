-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The finish fields a provider sets on its response metadata.
--
-- This module ports @libs/core/langchain_core/language_models/_finish_reason.py@
-- of @langchain-core@ 1.8.6. A provider writes the raw @finish_reason@, the
-- @normalized_finish_reason@ and, when relevant, the @finish_state@ on its
-- response metadata; the library reads the three keys and never invents a
-- reason. A key is read only when its value is a non-empty text, and the text
-- is copied unchanged. Core applies two corrections to the normalized reason:
-- a refusal block makes it @refusal@, and a @stop@ on a message with tool
-- calls becomes @tool_call@.
module LangChain.Core.LanguageModels.Stream.Finish
  ( FinishFields (..)
  , finishFields
  , stop
  , length
  , tool_call
  , refusal
  , other
  ) where

import Data.Aeson (Value (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Prelude hiding (length)

-- | The normalized finish reason @stop@.
stop :: Text
stop = "stop"

-- | The normalized finish reason @length@.
length :: Text
length = "length"

-- | The normalized finish reason @tool_call@.
tool_call :: Text
tool_call = "tool_call"

-- | The normalized finish reason @refusal@.
refusal :: Text
refusal = "refusal"

-- | The normalized finish reason @other@.
other :: Text
other = "other"

-- | The finish fields a provider set on a response metadata map.
--
-- Each field is 'Nothing' when the provider did not set it, or set it to a
-- value that is not a non-empty text.
data FinishFields = FinishFields
  { finishReason :: !(Maybe Text)
  -- ^ The raw provider finish reason, @finish_reason@.
  , finishNormalizedReason :: !(Maybe Text)
  -- ^ The provider's normalized finish reason, @normalized_finish_reason@.
  , finishState :: !(Maybe Text)
  -- ^ The provider's finish state, @finish_state@.
  }
  deriving stock (Eq, Show)

-- | Read the three finish keys of a response metadata map.
--
-- The Python @_finish_fields@ copies @finish_reason@,
-- @normalized_finish_reason@ and @finish_state@ from @response_metadata@ when
-- the value is truthy, and leaves every other key out. An absent map, a map
-- without those keys and a map whose values are not text all give the empty
-- record.
--
-- The two flags correct a present normalized reason only. A refusal block
-- makes it 'refusal', even when the provider normalized it to 'stop'; a
-- normalized 'stop' on a message with tool calls becomes 'tool_call'. Any
-- other value, including 'length' with tool calls, is kept, and the raw
-- reason and the finish state are never changed.
finishFields :: Maybe (Map Text Value) -> Bool -> Bool -> FinishFields
finishFields metadata hasToolCalls hasRefusal =
  FinishFields
    { finishReason = readField "finish_reason" metadata
    , finishNormalizedReason =
        correctNormalizedReason
          (readField "normalized_finish_reason" metadata)
          hasToolCalls
          hasRefusal
    , finishState = readField "finish_state" metadata
    }

-- | Apply the two provider-agnostic corrections to a present normalized
-- reason. An absent reason stays absent.
correctNormalizedReason :: Maybe Text -> Bool -> Bool -> Maybe Text
correctNormalizedReason Nothing _ _ = Nothing
correctNormalizedReason (Just normalized) hasToolCalls hasRefusal
  | hasRefusal = Just refusal
  | normalized == stop && hasToolCalls = Just tool_call
  | otherwise = Just normalized

-- | Look a truthy textual field up, copying its text unchanged.
readField :: Text -> Maybe (Map Text Value) -> Maybe Text
readField key metadata = do
  metadataMap <- metadata
  case Map.lookup key metadataMap of
    Just (String value)
      | not (Text.null value) -> Just value
    _ -> Nothing
