-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The chat model record, its input and its constructors.
--
-- This module ports the model surface of
-- @libs/core/langchain_core/language_models/chat_models.py@ of
-- @langchain-core@ 1.8.6. A 'ChatModel' supplies one required generation
-- operation and an optional stream operation, together with the identity and
-- the settings a call reads. The 'ModelInput' sum is the Python
-- @LanguageModelInput@: a text becomes one human message and a message list is
-- kept as is.
--
-- The cache setting and the token encoder live in 'BaseLanguageModel'; the
-- rate limiter, the streaming switch, the output version and the profile are
-- fields of the record. A model with no stream operation is still a valid
-- model: 'chatModelStream' is 'Nothing' and a caller that streams falls back to
-- one chunk built from the generated result.
module LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , ModelInput (..)
  , CallOptions (..)
  , defaultCallOptions
  , GenerateRequest (..)
  , defaultGenerateRequest
  , OutputVersion (..)
  , StreamingSwitch (..)
  , defaultChatModel
  , simpleChatModel
  , newChatModel
  , outputVersionOf
  , modelInputMessages
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Caches (CacheSetting (..))
import LangChain.Core.LanguageModels.Base (BaseLanguageModel (..))
import LangChain.Core.LanguageModels.ModelProfile (ModelProfile, warnModelProfile)
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , humanMessage
  )
import LangChain.Core.Outputs.ChatGeneration (ChatGenerationChunk, chatGeneration)
import LangChain.Core.Outputs.ChatResult (ChatResult (..))
import LangChain.Core.RateLimiters (RateLimiter)
import System.Environment (lookupEnv)

-- | The output version of message content.
--
-- The provider version keeps the content exactly as the provider wrote it. The
-- standard version replaces the content of every generated message with its
-- standard content blocks and records @v1@ under @output_version@ in the
-- response metadata.
data OutputVersion
  = ContentProviderVersion
  -- ^ Keep the content as the provider wrote it.
  | ContentStandardVersion
  -- ^ Replace the content with its standard content blocks.
  deriving stock (Eq, Show)

-- | The streaming switch of a model.
--
-- 'StreamingAllowed' uses the stream operation whenever the model has one,
-- 'StreamingDisabled' never uses it, and 'StreamingDisabledWithTools' uses it
-- only when the call passes no tools.
data StreamingSwitch
  = StreamingAllowed
  -- ^ Use the stream operation when the model supplies one.
  | StreamingDisabled
  -- ^ Never use the stream operation.
  | StreamingDisabledWithTools
  -- ^ Use the stream operation only when the call passes no tools.
  deriving stock (Eq, Show)

-- | The input of a model call.
--
-- This replaces the Python @LanguageModelInput@. A text becomes one human
-- message, a message list is used as is, and the message-like arm is added by
-- the messages layer when it is available.
data ModelInput
  = ModelText !Text
  -- ^ A text that becomes one human message.
  | ModelMessages ![Message]
  -- ^ A message list used unchanged.
  deriving stock (Eq, Show)

-- | The options of one model call.
--
-- The options carry the stop words that cut the provider output and the call
-- parameters the provider reads. The run configuration is added when the
-- callbacks layer is available.
data CallOptions = CallOptions
  { callStop :: ![Text]
  -- ^ The stop words that cut the output at the first occurrence.
  , callParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  }
  deriving stock (Eq, Show)

-- | The default call options: no stop words and no call parameters.
defaultCallOptions :: CallOptions
defaultCallOptions = CallOptions [] Map.empty

-- | The input one generation operation receives.
--
-- A provider reads the messages, the stop words and the call parameters. The
-- optional run manager and the bound tools are added when the callbacks and
-- tools layers are available.
data GenerateRequest = GenerateRequest
  { generateMessages :: ![Message]
  -- ^ The messages of the prompt.
  , generateStop :: ![Text]
  -- ^ The stop words that cut the output.
  , generateParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  }
  deriving stock (Eq, Show)

-- | The default generation request: no messages, no stop words and no
-- parameters.
defaultGenerateRequest :: GenerateRequest
defaultGenerateRequest = GenerateRequest [] [] Map.empty

-- | A chat model.
--
-- The generation operation is required. The stream operation is optional and
-- 'Nothing' means the model cannot stream, so the library falls back to one
-- chunk built from the generated result. The remaining fields are the identity
-- of the model and the settings a call reads.
data ChatModel = ChatModel
  { chatModelBase :: !BaseLanguageModel
  -- ^ The base settings: the cache, the verbose flag, the tags, the metadata
  -- and the optional token encoder.
  , chatModelType :: !Text
  -- ^ The text name of the model type, used for logging and tracing.
  , chatModelIdentifyingParams :: !(Map Text Value)
  -- ^ The parameters that identify the model, used in the cache key.
  , chatModelGenerate :: GenerateRequest -> IO ChatResult
  -- ^ The required generation operation.
  , chatModelStream :: !(Maybe (GenerateRequest -> IO [ChatGenerationChunk]))
  -- ^ The optional stream operation; 'Nothing' means the model cannot stream.
  , chatModelRateLimiter :: !(Maybe RateLimiter)
  -- ^ The optional rate limiter a call acquires a token from.
  , chatModelDisableStreaming :: !StreamingSwitch
  -- ^ The streaming switch of the model.
  , chatModelOutputVersion :: !(Maybe OutputVersion)
  -- ^ The output version of message content; 'Nothing' is resolved by
  -- 'newChatModel'.
  , chatModelProfile :: !(Maybe ModelProfile)
  -- ^ The optional capability profile of the model.
  , chatModelCombineOutputs :: [Maybe Value] -> Value
  -- ^ The combination of the provider outputs of a batch.
  }

-- | Build a chat model with the default settings.
--
-- The cache setting is 'CacheDefault', the streaming switch is
-- 'StreamingAllowed', there is no stream operation, no rate limiter, no
-- profile and no identifying parameter. The output version stays 'Nothing'
-- until 'newChatModel' resolves it, and the provider outputs of a batch
-- combine to the empty object.
defaultChatModel :: Text -> (GenerateRequest -> IO ChatResult) -> ChatModel
defaultChatModel modelType generateOperation =
  ChatModel
    { chatModelBase = defaultBaseLanguageModel
    , chatModelType = modelType
    , chatModelIdentifyingParams = Map.empty
    , chatModelGenerate = generateOperation
    , chatModelStream = Nothing
    , chatModelRateLimiter = Nothing
    , chatModelDisableStreaming = StreamingAllowed
    , chatModelOutputVersion = Nothing
    , chatModelProfile = Nothing
    , chatModelCombineOutputs = const (Object KeyMap.empty)
    }

-- | Build a chat model whose generation operation returns one message.
--
-- The message is wrapped in a one-candidate 'ChatResult' with no provider
-- output, following the Python @SimpleChatModel@ helper.
simpleChatModel :: Text -> (GenerateRequest -> IO Message) -> ChatModel
simpleChatModel modelType generateMessage =
  defaultChatModel
    modelType
    (\request -> messageChatResult <$> generateMessage request)

-- | Resolve the settings of a chat model that need the process.
--
-- The output version is read from the @LC_OUTPUT_VERSION@ environment
-- variable when the record carries none: @v1@ gives 'ContentStandardVersion'
-- and any other value, or an unset variable, gives 'ContentProviderVersion'.
-- A profile is checked with 'warnModelProfile', which writes one warning to
-- standard error when the profile holds an undeclared key.
newChatModel :: ChatModel -> IO ChatModel
newChatModel model = do
  version <- case chatModelOutputVersion model of
    Just explicitVersion -> pure explicitVersion
    Nothing -> resolveOutputVersion
  case chatModelProfile model of
    Nothing -> pure ()
    Just profile -> warnModelProfile profile
  pure model {chatModelOutputVersion = Just version}

-- | The resolved output version of a model.
--
-- An explicit version is returned unchanged. A record that was built directly
-- and never passed through 'newChatModel' is treated as the provider version.
outputVersionOf :: ChatModel -> OutputVersion
outputVersionOf model = case chatModelOutputVersion model of
  Just version -> version
  Nothing -> ContentProviderVersion

-- | Convert the input of a call into a message list.
--
-- A text becomes one human message whose content is the text. A message list
-- is returned unchanged.
modelInputMessages :: ModelInput -> [Message]
modelInputMessages (ModelText text) =
  [Human (humanMessage (TextContent text))]
modelInputMessages (ModelMessages messages) = messages

-- | The base settings of a fresh model.
defaultBaseLanguageModel :: BaseLanguageModel
defaultBaseLanguageModel =
  BaseLanguageModel
    { baseCache = CacheDefault
    , baseVerbose = False
    , baseTags = []
    , baseMetadata = Map.empty
    , baseTokenize = Nothing
    }

-- | Wrap one generated message in a chat result.
messageChatResult :: Message -> ChatResult
messageChatResult message =
  ChatResult
    { chatResultGenerations = [chatGeneration message Nothing]
    , chatResultOutput = Nothing
    }

-- | Read the default output version from the environment.
resolveOutputVersion :: IO OutputVersion
resolveOutputVersion = do
  configured <- lookupEnv "LC_OUTPUT_VERSION"
  pure $ case configured of
    Just "v1" -> ContentStandardVersion
    _ -> ContentProviderVersion
