-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The base language model and its token counter.
--
-- This module ports the token-counting part of
-- @libs/core/langchain_core/language_models/base.py@ of @langchain-core@
-- 1.8.6. A 'BaseLanguageModel' carries the settings a model call reads and an
-- optional token encoder. The encoder is supplied by the caller because the
-- Python default loads the GPT-2 tokenizer from the @transformers@ package,
-- which is not a dependency of this library; without an encoder, counting
-- fails with 'NoTokenEncoder'.
module LangChain.Core.LanguageModels.Base
  ( BaseLanguageModel (..)
  , ChatModelError (..)
  , defaultBufferOptions
  , getTokenIds
  , getNumTokens
  , getNumTokensFromMessages
  ) where

import Control.Exception (Exception)
import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)
import LangChain.Core.Caches (CacheSetting)
import LangChain.Core.Messages
  ( BufferFormat (..)
  , BufferOptions (..)
  , Message
  , MessageError (..)
  , getBufferString
  )

-- | The settings every language model shares.
--
-- The cache setting, verbose flag, tags and metadata are read by a model call;
-- the token encoder is the optional function that turns a text into token
-- identifiers. A model with no encoder cannot count tokens and fails with
-- 'NoTokenEncoder'.
data BaseLanguageModel = BaseLanguageModel
  { baseCache :: !CacheSetting
  -- ^ The response cache setting of the model.
  , baseVerbose :: !Bool
  -- ^ Whether the model reports verbose output.
  , baseTags :: ![Text]
  -- ^ The tags attached to every run of the model.
  , baseMetadata :: !(Map Text Value)
  -- ^ The metadata attached to every run of the model.
  , baseTokenize :: !(Maybe (Text -> [Int]))
  -- ^ The optional token encoder; 'Nothing' means no encoder is configured.
  }

-- | A failure of a base language model operation.
data ChatModelError
  = -- | No token encoder was supplied to the model.
    NoTokenEncoder
  | -- | The buffered form of a message could not be built.
    InvalidModelInput !Text
  deriving stock (Eq)

-- | Show the Python message of a base language model failure.
instance Show ChatModelError where
  show NoTokenEncoder = "No token encoder is configured for this model."
  show (InvalidModelInput text) = show text

-- | A base language model failure can abort a model call.
instance Exception ChatModelError

-- | The default buffer options: the Python role prefixes, a newline separator
-- and the prefix format.
defaultBufferOptions :: BufferOptions
defaultBufferOptions =
  BufferOptions
    { bufferHumanPrefix = "Human"
    , bufferAiPrefix = "AI"
    , bufferSystemPrefix = "System"
    , bufferFunctionPrefix = "Function"
    , bufferToolPrefix = "Tool"
    , bufferSeparator = "\n"
    , bufferFormat = PrefixFormat
    }

-- | The token identifiers of a text.
--
-- The model's encoder is applied to the text. Without an encoder the call
-- fails with 'NoTokenEncoder', whose message is
-- @No token encoder is configured for this model.@.
getTokenIds :: BaseLanguageModel -> Text -> Either ChatModelError [Int]
getTokenIds model text = case baseTokenize model of
  Just encode -> Right (encode text)
  Nothing -> Left NoTokenEncoder

-- | The number of tokens of a text.
--
-- The count is the length of the identifier list of 'getTokenIds'.
getNumTokens :: BaseLanguageModel -> Text -> Either ChatModelError Int
getNumTokens model text = length <$> getTokenIds model text

-- | The number of tokens of a message list.
--
-- The count is the sum, over the messages, of the number of tokens of the
-- buffered form of each message. The tool schemas are accepted at any type and
-- ignored, following the Python base implementation with its warning removed.
getNumTokensFromMessages ::
  BaseLanguageModel ->
  [Message] ->
  [schema] ->
  Either ChatModelError Int
getNumTokensFromMessages model messages _tools =
  sum <$> traverse countMessage messages
  where
    countMessage message =
      case getBufferString defaultBufferOptions [message] of
        Left (MessageError text) -> Left (InvalidModelInput text)
        Right buffer -> getNumTokens model buffer
