-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Content normalisation before a model call.
--
-- Rewrites the OpenAI and LangChain v0 content shapes a message may hold into
-- standard blocks, leaving an already standard message unchanged. The
-- 'ContentNormalizable' class names what a message type must expose to be
-- normalised, and the local 'NormalizeTestMessage' type exercises it.
module LangChain.Core.Messages.Content.Normalize
   ( ContentNormalizable (..)
   , NormalizeTestMessage (..)
   ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)

-- | A message whose content and response metadata can be read and rebuilt.
--
-- The four accessors are the contract for normalisation: read the raw content
-- and metadata, and write them back while keeping the other half of the message.
class ContentNormalizable m where
  -- | The raw JSON content of the message, read for normalisation.
  normalizableContent :: m -> Value
  -- | Replace the raw JSON content of the message.
  withNormalizableContent :: Value -> m -> m
  -- | The response metadata the message carries, kept for a round trip.
  normalizableResponseMetadata :: m -> Map Text Value
  -- | Replace the response metadata of the message.
  withNormalizableResponseMetadata :: Map Text Value -> m -> m

-- | A local message type built to exercise the 'ContentNormalizable' class.
--
-- Its content is a bare 'Value' and its metadata is a map of text keys to JSON
-- values, so both survive a round trip through the class.
data NormalizeTestMessage = NormalizeTestMessage
   { normalizeTestMessageContent :: !Value
   -- ^ The raw JSON content of the message.
   , normalizeTestMessageMetadata :: !(Map Text Value)
   -- ^ The metadata the message carries.
   } deriving stock (Eq, Show)

-- | The instance of 'ContentNormalizable' for the local test message.
instance ContentNormalizable NormalizeTestMessage where
  normalizableContent = normalizeTestMessageContent
  withNormalizableContent content message =
    message {normalizeTestMessageContent = content}
  normalizableResponseMetadata = normalizeTestMessageMetadata
  withNormalizableResponseMetadata metadata message =
    message {normalizeTestMessageMetadata = metadata}
