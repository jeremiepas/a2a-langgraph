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
  , Runnable (..)
  , runnableLambda
  , invoke
  , CallOptions (..)
  , defaultCallOptions
  , GenerateRequest (..)
  , defaultGenerateRequest
  , OutputVersion (..)
  , StreamingSwitch (..)
  , ToolDefinition (..)
  , ToolChoice (..)
  , StructuredStrategy (..)
  , StructuredOptions (..)
  , defaultStructuredOptions
  , StructuredOutput (..)
  , ChatModelStreamError (..)
  , ChatModelCacheError (..)
  , ChatModelError (..)
  , defaultChatModel
  , simpleChatModel
  , newChatModel
  , outputVersionOf
  , modelInputMessages
  , invokeChatModel
  , chatModelRunnable
  , batchChatModel
  , generatePromptChatModel
  , generateChatModel
  , generateWithCache
  , cachePromptKey
  , cacheModelKey
  , shouldStream
  , streamChatModel
  , streamChatModelWithManager
  , chunksLlmResponse
  , messageOfChunk
  , bindTools
  , requireStructuredStrategy
  , formatForTracing
  , CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , HandlerIgnore (..)
  , LlmResponse (..)
  , RunId (..)
  , RunnableConfig (..)
  , addHandler
  , defaultHandlerIgnore
  , defaultRunnableConfig
  , emptyManager
  , noopHandler
  , AIMessage (..)
  , AIMessageChunk (..)
  , BaseMessage (..)
  , ChunkPosition (..)
  , Content (..)
  , ContentBlock
  , contentBlockFromValue
  , contentBlockToValue
  , HumanMessage (..)
  , HumanMessageChunk (..)
  , Message (..)
  , MessageChunk (..)
  , MessageError (..)
  , MessageLike (..)
  , SystemMessage (..)
  , ToolCallChunk (..)
  , UsageMetadata (..)
  , aiMessage
  , aiMessageChunk
  , humanMessage
  , humanMessageChunk
  , messageAdditionalKwargs
  , messageBase
  , messageContent
  , messageFromValue
  , messageId
  , messageName
  , messageResponseMetadata
  , messageText
  , messageToValue
  , messageUsageMetadata
  , mergeDicts
  , systemMessage
  , toMessages
  ) where

import Control.Applicative ((<|>))
import Control.Exception (Exception, SomeException, evaluate, onException, throw, throwIO, toException, try)
import Control.Monad (forM, forM_)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), encode, toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as TextLazy
import qualified Data.Text.Lazy.Encoding as TextLazyEncoding
import LangChain.Core.Caches (Cache (..), CacheSetting (..))
import LangChain.Core.Globals (getLlmCache)
import LangChain.Core.Callbacks.Base
import LangChain.Core.Callbacks.Config
import LangChain.Core.Callbacks.Manager
  ( RunManager (..)
  , StartOptions (..)
  , defaultStartOptions
  , llmEnd
  , llmError
  , llmNewToken
  , onChatModelStart
  )
import LangChain.Core.LanguageModels.Base
  ( BaseLanguageModel (..)
  )
import LangChain.Core.LanguageModels.ModelProfile (ModelProfile, warnModelProfile)
import LangChain.Core.Messages
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , chatGeneration
  , mergeChatGenerationChunks
  )
import LangChain.Core.Outputs.ChatResult
  ( ChatResult (..)
  , GenerationValue (..)
  )
import LangChain.Core.Outputs.Generation (generationInfo, generationText)
import LangChain.Core.Outputs.LLMResult (LLMResult (..))
import LangChain.Core.Outputs.RunInfo (RunInfo (..))
import LangChain.Core.RateLimiters (RateLimiter (..))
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

-- | A tool a caller binds to a chat model.
--
-- A provider reads the definitions from the 'GenerateRequest' of every call
-- and converts them to its wire form. The three arms mirror the definition
-- sum of @a2a-langgraph-core-tools@: a tool, a JSON schema and a declared
-- function.
data ToolDefinition
  = DefinitionTool !Value
  -- ^ A tool, represented by the JSON description of the tool.
  | DefinitionSchema !Value
  -- ^ A JSON schema whose @title@ names the tool.
  | DefinitionFunction !Text !(Maybe Text) ![Value]
  -- ^ A declared function: its name, its optional description and the JSON
  -- schemas of its arguments.
  deriving stock (Eq, Show)

-- | The tool choice of a chat model call.
--
-- The four states follow the Python model: let the model choose, require any
-- tool call, require no tool call, or require one named tool.
data ToolChoice
  = ChoiceModel
  -- ^ Let the model choose whether to call a tool.
  | ChoiceAny
  -- ^ Require a call to any bound tool.
  | ChoiceNone
  -- ^ Require that the model call no tool.
  | ChoiceNamed !Text
  -- ^ Require a call to the tool with the given name.
  deriving stock (Eq, Show)

-- | Write a tool definition in its JSON form.
instance ToJSON ToolDefinition where
  toJSON (DefinitionTool value) = value
  toJSON (DefinitionSchema value) = value
  toJSON (DefinitionFunction name description arguments) =
    Object
      ( KeyMap.fromList
          [ ("type", String "function")
          , ( "function"
            , Object
                ( KeyMap.fromList
                    [ ("name", String name)
                    , ("description", maybe Null String description)
                    , ("parameters", toJSON arguments)
                    ]
                )
            )
          ]
      )

-- | Write a tool choice in its JSON form.
instance ToJSON ToolChoice where
  toJSON ChoiceModel = String "auto"
  toJSON ChoiceAny = String "any"
  toJSON ChoiceNone = String "none"
  toJSON (ChoiceNamed name) =
    Object
      ( KeyMap.fromList
          [ ("type", String "function")
          , ( "function"
            , Object (KeyMap.fromList [("name", String name)])
            )
          ]
      )

-- | The strategy a structured-output request asks a model to use.
--
-- The tool-call strategy binds the schema as one tool and requires a tool
-- call. The JSON-mode and JSON-schema strategies ask the provider to produce
-- JSON directly, so a model offers them only when it lists them.
data StructuredStrategy
  = StructuredToolCall
  -- ^ Ask the model for a tool call whose arguments match the schema.
  | StructuredJsonMode
  -- ^ Ask the model for JSON without an explicit schema.
  | StructuredJsonSchema
  -- ^ Ask the model for JSON that follows the schema.
  deriving stock (Eq, Ord, Show)

-- | The options of a structured-output wrapper.
--
-- The strategy selects the provider technique. The remaining options carry the
-- @include_raw@ shape, an optional schema name, the provider @strict@ flag and
-- any extra provider keys.
data StructuredOptions = StructuredOptions
  { structuredIncludeRaw :: !Bool
  -- ^ Return a 'StructuredRaw' value instead of a 'StructuredParsed' one.
  , structuredStrategy :: !StructuredStrategy
  -- ^ The structured-output strategy the wrapper asks the model for.
  , structuredName :: !(Maybe Text)
  -- ^ An explicit schema name; when absent the schema supplies the name.
  , structuredStrict :: !(Maybe Bool)
  -- ^ The provider @strict@ flag, kept for a provider that accepts one.
  , structuredExtra :: !(Map Text Value)
  -- ^ Extra provider keys, kept for a provider that accepts them.
  }
  deriving stock (Eq, Show)

-- | The default structured options: no raw message, the tool-call strategy, no
-- explicit name, no strict flag and no extra keys.
defaultStructuredOptions :: StructuredOptions
defaultStructuredOptions =
  StructuredOptions
    { structuredIncludeRaw = False
    , structuredStrategy = StructuredToolCall
    , structuredName = Nothing
    , structuredStrict = Nothing
    , structuredExtra = Map.empty
    }

-- | The result of a structured-output call.
--
-- Without the raw message the wrapper returns 'StructuredParsed': the parsed
-- value or 'Nothing' when the model made no matching tool call. With the raw
-- message it returns 'StructuredRaw', which keeps the message, the parsed value
-- or 'Nothing', and the parsing failure or 'Nothing'.
data StructuredOutput
  = StructuredParsed !(Maybe Value)
  -- ^ The parsed argument object, or 'Nothing' when no call matched.
  | StructuredRaw
      { structuredRawMessage :: !Message
      -- ^ The message the model returned.
      , structuredParsedValue :: !(Maybe Value)
      -- ^ The parsed argument object, or 'Nothing' when there was none.
      , structuredParsingError :: !(Maybe SomeException)
      -- ^ The parsing failure, or 'Nothing' when parsing succeeded.
      }
  deriving stock (Show)

-- | A failure of a streaming chat model call.
--
-- The stream operation may yield no chunk, and the fallback of a model without
-- a stream operation may generate a message that cannot become an assistant
-- message chunk.
data ChatModelStreamError
  = -- | The stream operation returned no generation chunk.
    NoGenerationChunks
  | -- | The generated message that the fallback received is not an assistant
    -- message.
    StreamChunkNotAssistant
  deriving stock (Eq)

-- | Show the Python message of a streaming chat model failure.
instance Show ChatModelStreamError where
  show NoGenerationChunks = "No generation chunks were returned"
  show StreamChunkNotAssistant = "Stream chunk is not an assistant message"

-- | A streaming chat model failure can abort a call.
instance Exception ChatModelStreamError

-- | A failure of the cache path of a model call.
--
-- The only failure is a model whose cache setting requires the process-wide
-- cache while no global cache is set.
data ChatModelCacheError
  = -- | The model was asked to cache but found no global cache.
    AskedToCacheWithoutCache
  deriving stock (Eq)

-- | Show the Python message of a cache failure.
instance Show ChatModelCacheError where
  show AskedToCacheWithoutCache =
    "Asked to cache, but no cache found at `langchain.cache`."

-- | A cache failure can abort a model call.
instance Exception ChatModelCacheError

-- | A failure of tool binding or structured output of a chat model.
--
-- A provider may not implement tool binding, and a model may not offer a
-- structured-output strategy that the caller asks for.
data ChatModelError
  = -- | The model does not implement binding tools.
    BindToolsNotImplemented
  | -- | The model does not implement structured output.
    StructuredOutputNotImplemented
  | -- | The model does not offer the structured-output strategy.
    UnsupportedStructuredStrategy !StructuredStrategy
  deriving stock (Eq)

-- | Show the Python message of a chat model failure.
instance Show ChatModelError where
  show BindToolsNotImplemented =
    "bind_tools is not implemented for this model."
  show StructuredOutputNotImplemented =
    "with_structured_output is not implemented for this model."
  show (UnsupportedStructuredStrategy strategy) =
    "Unsupported structured output strategy: " <> show strategy

-- | A chat model failure can abort a call.
instance Exception ChatModelError

-- | The input of a model call.
--
-- This replaces the Python @LanguageModelInput@. A text becomes one human
-- message, a message list is used as is, and a message-like list is converted
-- with 'toMessages'.
data ModelInput
  = ModelText !Text
  -- ^ A text that becomes one human message.
  | ModelMessages ![Message]
  -- ^ A message list used unchanged.
  | ModelMessageLikes ![MessageLike]
  -- ^ Message-like values converted with 'toMessages'.
  deriving stock (Eq, Show)

-- | Write a model input in the JSON form of the runnable boundary.
--
-- A text is written as a JSON string, a message list as an array of message
-- values and a message-like list as an array of message-like values, which is
-- the Python @LanguageModelInput@ encoding.
instance ToJSON ModelInput where
  toJSON (ModelText text) = String text
  toJSON (ModelMessages messages) = toJSON (map messageToValue messages)
  toJSON (ModelMessageLikes likes) = toJSON likes

-- | Read a model input from the JSON form of the runnable boundary.
--
-- A JSON string becomes a 'ModelText'. A JSON array whose elements are all
-- messages becomes a 'ModelMessages'; any other array becomes a
-- 'ModelMessageLikes'. Any other value is refused.
instance FromJSON ModelInput where
  parseJSON (String text) = pure (ModelText text)
  parseJSON (Array values) =
    case traverse (parseMaybe (parseJSON :: Value -> Parser MessageLike)) (toList values) of
      Just likes
        | Just messages <- traverse messageFromValue (toList values) ->
            pure (ModelMessages messages)
        | otherwise -> pure (ModelMessageLikes likes)
      Nothing -> fail "ModelInput array contains an invalid message-like value"
  parseJSON invalid =
    fail
      ( "ModelInput must be a string or an array of messages, got "
          <> show invalid
      )

-- | A runnable value over an input and an output type.
--
-- This is the small part of the runnable record the model bridge needs: a
-- name for tracing and one invoke operation. The full runnable combinators
-- are provided by @a2a-langgraph-core-runnables@.
data Runnable i o = Runnable
  { runnableName :: !Text
  -- ^ The name of the runnable, used for logging and tracing.
  , runnableInvoke :: RunnableConfig -> i -> IO o
  -- ^ The invoke operation of the runnable.
  }

-- | Build a runnable from one invoke function.
runnableLambda :: (RunnableConfig -> i -> IO o) -> Runnable i o
runnableLambda = Runnable "RunnableLambda"

-- | Invoke a runnable with a configuration and an input.
invoke :: Runnable i o -> RunnableConfig -> i -> IO o
invoke runnable = runnableInvoke runnable

-- | The options of one model call.
--
-- The options carry the configuration of the run, the stop words that cut the
-- provider output, the call parameters the provider reads and the tool
-- definitions bound to the call.
data CallOptions = CallOptions
  { callConfig :: !RunnableConfig
  -- ^ The configuration of the call: its run identifier, tags, metadata and
  -- callbacks.
  , callStop :: ![Text]
  -- ^ The stop words that cut the output at the first occurrence.
  , callParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  , callTools :: ![ToolDefinition]
  -- ^ The tool definitions passed to the call.
  , callToolChoice :: !(Maybe ToolChoice)
  -- ^ The tool choice passed to the call, when one is set.
  }
  deriving stock (Eq, Show)

-- | The default call options: the default configuration, no stop words, no
-- call parameters, no tools and no tool choice.
defaultCallOptions :: CallOptions
defaultCallOptions =
  CallOptions defaultRunnableConfig [] Map.empty [] Nothing

-- | The input one generation operation receives.
--
-- A provider reads the messages, the stop words, the call parameters and the
-- effective tools and tool choice of the call.
data GenerateRequest = GenerateRequest
  { generateMessages :: ![Message]
  -- ^ The messages of the prompt.
  , generateStop :: ![Text]
  -- ^ The stop words that cut the output.
  , generateParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  , generateTools :: ![ToolDefinition]
  -- ^ The tool definitions passed to the provider.
  , generateToolChoice :: !(Maybe ToolChoice)
  -- ^ The tool choice passed to the provider, when one is set.
  }
  deriving stock (Eq, Show)

-- | The default generation request: no messages, no stop words, no
-- parameters, no tools and no tool choice.
defaultGenerateRequest :: GenerateRequest
defaultGenerateRequest = GenerateRequest [] [] Map.empty [] Nothing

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
  , chatModelSupportsTools :: !Bool
  -- ^ Whether the provider implements tool binding.
  , chatModelStructuredStrategies :: ![StructuredStrategy]
  -- ^ The structured-output strategies the provider offers beyond the
  -- tool-call strategy; the tool-call strategy needs only tool support.
  , chatModelStructuredCall :: !(Maybe (Value -> StructuredOptions -> IO StructuredOutput))
  -- ^ The provider hook for the JSON-mode and JSON-schema strategies; those
  -- strategies are offered only when the hook is present.
  , chatModelCombineOutputs :: [Maybe Value] -> Value
  -- ^ The combination of the provider outputs of a batch.
  , chatModelBoundTools :: ![ToolDefinition]
  -- ^ The tools bound to every call by 'bindTools'.
  , chatModelBoundToolChoice :: !(Maybe ToolChoice)
  -- ^ The tool choice bound by 'bindTools', when one is set.
  }

-- | Build a chat model with the default settings.
--
-- The cache setting is 'CacheDefault', the streaming switch is
-- 'StreamingAllowed', there is no stream operation, no rate limiter, no
-- profile, no structured-output strategy, no structured-output hook and no
-- identifying parameter. The
-- output version stays 'Nothing' until 'newChatModel' resolves it, and the
-- provider outputs of a batch combine to the empty object.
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
    , chatModelSupportsTools = False
    , chatModelStructuredStrategies = []
    , chatModelStructuredCall = Nothing
    , chatModelCombineOutputs = const (Object KeyMap.empty)
    , chatModelBoundTools = []
    , chatModelBoundToolChoice = Nothing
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
-- is returned unchanged. A message-like list goes through 'toMessages'; an
-- invalid value raises its 'MessageError'.
modelInputMessages :: ModelInput -> [Message]
modelInputMessages (ModelText text) =
  [MessageHuman (humanMessage (TextContent text))]
modelInputMessages (ModelMessages messages) = messages
modelInputMessages (ModelMessageLikes likes) =
  either throw id (toMessages likes)

-- | Invoke a chat model over one input and return its first candidate message.
--
-- The input is converted to a message list with 'modelInputMessages' and the
-- call runs through 'generatePromptChatModel'. The first candidate of the first
-- prompt is returned as is; a cached plain generation is turned into an
-- assistant message holding its text. A result that holds no candidate fails.
invokeChatModel :: ChatModel -> ModelInput -> CallOptions -> IO Message
invokeChatModel model input options = do
  result <- generatePromptChatModel model [input] options
  case llmResultGenerations result of
    (candidate : _) : _ -> pure (candidateMessage candidate)
    _ -> throwIO (userError "invokeChatModel: the model returned no generation")

-- | Expose a chat model as a runnable over 'ModelInput'.
--
-- The runnable invokes the model once with the configuration of the run and
-- the default call options: no stop words, no call parameters and no bound
-- tools of its own. The message of the first candidate is returned unchanged.
chatModelRunnable :: ChatModel -> Runnable ModelInput Message
chatModelRunnable model =
  runnableLambda $ \config input ->
    invokeChatModel model input defaultCallOptions {callConfig = config}

-- | Run one model call per input and return one message per input.
--
-- Every input is invoked with its own configuration from 'configsForBatch', so
-- the results keep the input order, each input gets its own run and every run
-- reports a batch size of one. The first input keeps the run identifier of the
-- call configuration and the others receive a fresh run. An empty input list
-- makes no call and returns no message.
batchChatModel :: ChatModel -> [ModelInput] -> CallOptions -> IO [Message]
batchChatModel model inputs options =
  forM
    (zip (configsForBatch (callConfig options) (length inputs)) inputs)
    (\(config, input) ->
      invokeChatModel model input options {callConfig = config}
    )

-- | Whether a streaming call uses the stream operation of a model.
--
-- Streaming needs a stream operation and a switch that allows it.
-- 'StreamingAllowed' uses the operation whenever the model has one,
-- 'StreamingDisabled' never uses it, and 'StreamingDisabledWithTools' uses it
-- only when the call and the model carry no tools.
shouldStream :: ChatModel -> CallOptions -> Bool
shouldStream model options =
  case chatModelStream model of
    Nothing -> False
    Just _ ->
      case chatModelDisableStreaming model of
        StreamingAllowed -> True
        StreamingDisabled -> False
        StreamingDisabledWithTools -> null (effectiveTools model options)

-- | The tools a call passes to the provider.
--
-- Call-level tools take precedence over tools bound with 'bindTools'.
effectiveTools :: ChatModel -> CallOptions -> [ToolDefinition]
effectiveTools model options
  | null (callTools options) = chatModelBoundTools model
  | otherwise = callTools options

-- | The tool choice a call passes to the provider.
--
-- A call-level choice takes precedence over the choice bound with 'bindTools'.
effectiveToolChoice :: ChatModel -> CallOptions -> Maybe ToolChoice
effectiveToolChoice model options =
  callToolChoice options <|> chatModelBoundToolChoice model

-- | Stream one chat model call and yield its message chunks.
--
-- When the model supplies a stream operation and 'shouldStream' allows it, the
-- call opens one run, reports a chat-model start event and walks the provider
-- chunks: every chunk receives an identifier (the provider identifier when the
-- provider assigned one, a run-derived identifier otherwise), the generation
-- info is copied into the message response metadata, the standard output
-- version rewrites the content, and every chunk is reported with
-- 'llmNewToken'. When the provider did not mark a last chunk, a final empty
-- chunk marked 'ChunkLast' is appended. Otherwise the call falls back
-- to the non-streaming call: exactly one chunk holds the result of
-- 'invokeChatModel'. A fallback result that is not an assistant message fails
-- with 'StreamChunkNotAssistant'. An empty provider stream fails with
-- 'NoGenerationChunks', and a provider failure is reported with 'llmError'
-- before it is rethrown.
streamChatModel :: ChatModel -> ModelInput -> CallOptions -> IO [MessageChunk]
streamChatModel model input options =
  case chatModelStream model of
    Just stream
      | shouldStream model options ->
          streamWithCallbacks model stream input options
    _ -> fallbackChunk
  where
    fallbackChunk = do
      message <- invokeChatModel model input options
      case message of
        MessageAI assistant -> pure [AIChunk (chunkOfMessage assistant)]
        _ -> throwIO StreamChunkNotAssistant

-- | Stream one chat model call under a run manager the caller owns.
--
-- The call opens no run and reports no callback: the caller keeps the run and
-- decides when to report its end or its failure, so a typed event stream can
-- report them exactly once. The run manager only names the run: a chunk
-- without a provider identifier receives the identifier derived from it, as
-- 'streamChatModel' does. The chunks are the chunks of 'streamChatModel': the
-- provider identifier is carried to the later chunks, the generation info is
-- copied into the response metadata, the output version rewrites the content
-- and a final empty chunk marked 'ChunkLast' follows a provider that did not
-- mark one. A model without a usable stream operation yields one chunk built
-- from the generated result and fails with 'StreamChunkNotAssistant' when that
-- result is not an assistant message.
--
-- The result is a pull action: every call returns the next chunk, and
-- 'Nothing' once the chunks are exhausted, so the provider is asked for a
-- chunk only when the consumer pulls one. A provider that yields no chunk
-- gives 'Nothing' on the first pull; the caller reports 'NoGenerationChunks'.
-- A provider failure is raised by the pull that meets it, or by this call when
-- the provider cannot start.
streamChatModelWithManager ::
  RunManager ->
  ChatModel ->
  ModelInput ->
  CallOptions ->
  IO (IO (Maybe MessageChunk))
streamChatModelWithManager runManager model input options =
  case chatModelStream model of
    Just stream
      | shouldStream model options -> do
          providerChunks <- stream (streamRequest model input options)
          stateRef <-
            newIORef
              PullState
                { pullRemaining = providerChunks
                , pullProviderIdentifier = Nothing
                , pullIndexState = (-1, "")
                , pullLastChunk = Nothing
                , pullFinished = False
                }
          pure (pullProviderChunk model runIdentifier stateRef)
    _ -> do
      chunk <- generatedChunk
      doneRef <- newIORef False
      pure $ do
        done <- readIORef doneRef
        if done
          then pure Nothing
          else do
            writeIORef doneRef True
            pure (Just chunk)
  where
    runIdentifier = deriveRunMessageId (runManagerId runManager)
    generatedChunk = do
      result <-
        generateWithCache
          model
          (modelInputMessages input)
          options
      let rewritten = rewriteChatResult (outputVersionOf model) result
      case chatResultGenerations rewritten of
        generation : _ ->
          case chatGenerationMessage generation of
            MessageAI assistant -> pure (AIChunk (chunkOfMessage assistant))
            _ -> throwIO StreamChunkNotAssistant
        [] -> throwIO (userError "streamChatModelWithManager: the model returned no generation")

-- | The state of a pull over the provider chunks of a stream.
data PullState = PullState
  { pullRemaining :: [ChatGenerationChunk]
  -- ^ The provider chunks not pulled yet.
  , pullProviderIdentifier :: !(Maybe Text)
  -- ^ The provider identifier carried to the later chunks.
  , pullIndexState :: !(Int, Text)
  -- ^ The running block index and block type of the standard output version.
  , pullLastChunk :: !(Maybe ChatGenerationChunk)
  -- ^ The last processed chunk, which decides the appended final chunk.
  , pullFinished :: !Bool
  -- ^ Whether the stream ended or failed.
  }

-- | Pull the next processed chunk of a provider stream.
--
-- After the provider chunks the final empty chunk of 'appendLastChunk' is
-- yielded when it applies. A failure ends the pull, so a later pull does not
-- ask the provider again.
pullProviderChunk ::
  ChatModel ->
  Text ->
  IORef PullState ->
  IO (Maybe MessageChunk)
pullProviderChunk model runIdentifier stateRef = do
  state <- readIORef stateRef
  if pullFinished state
    then pure Nothing
    else do
      next <-
        nextProcessedChunk
          runIdentifier
          (outputVersionOf model)
          (pullProviderIdentifier state)
          (pullIndexState state)
          (pullRemaining state)
          `onException` writeIORef stateRef state {pullFinished = True}
      case next of
        Just (processed, providerIdentifier, indexState, rest) -> do
          writeIORef
            stateRef
            state
              { pullRemaining = rest
              , pullProviderIdentifier = providerIdentifier
              , pullIndexState = indexState
              , pullLastChunk = Just processed
              }
          pure (Just (chatGenerationChunkMessage processed))
        Nothing -> do
          writeIORef stateRef state {pullFinished = True}
          pure $ case pullLastChunk state of
            Nothing -> Nothing
            Just lastChunk ->
              case drop
                1
                ( appendLastChunk
                    (pullProviderIdentifier state)
                    runIdentifier
                    [lastChunk]
                ) of
                appended : _ -> Just (chatGenerationChunkMessage appended)
                [] -> Nothing

-- | The end response of a call from its message chunks.
--
-- The chunks merge into one generation, which is the single candidate of the
-- single prompt, as the end response of 'streamChatModel'. No chunk gives a
-- response without generation.
chunksLlmResponse :: [MessageChunk] -> LlmResponse
chunksLlmResponse chunks =
  streamLlmResponse (map (`ChatGenerationChunk` Nothing) chunks)

-- | Bind a list of tool definitions and a tool choice to a model.
--
-- A model whose provider does not implement tool binding is refused with
-- 'BindToolsNotImplemented'. Otherwise every call of the returned model carries
-- the definitions and the choice in its 'GenerateRequest' and in its cache key;
-- the messages and the result types are unchanged. Binding a model again
-- replaces the definitions of the earlier binding.
bindTools ::
  ChatModel ->
  [ToolDefinition] ->
  ToolChoice ->
  Either ChatModelError ChatModel
bindTools model tools choice
  | not (chatModelSupportsTools model) = Left BindToolsNotImplemented
  | otherwise =
      Right
        model
          { chatModelBoundTools = tools
          , chatModelBoundToolChoice = Just choice
          , chatModelGenerate =
              \request -> chatModelGenerate model (withTools request)
          , chatModelStream =
              fmap
                (\stream request -> stream (withTools request))
                (chatModelStream model)
          }
  where
    withTools request
      | null (generateTools request)
      , generateToolChoice request == Nothing =
          request
            { generateTools = tools
            , generateToolChoice = Just choice
            }
      | otherwise = request

-- | Check that a model offers a structured-output strategy.
--
-- The tool-call strategy needs tool support. The JSON-mode and JSON-schema
-- strategies need tool support, must be listed in
-- 'chatModelStructuredStrategies' and must supply 'chatModelStructuredCall'. A
-- model that does not offer the strategy is refused with
-- 'UnsupportedStructuredStrategy', which names it.
requireStructuredStrategy ::
  ChatModel ->
  StructuredStrategy ->
  Either ChatModelError StructuredStrategy
requireStructuredStrategy model strategy
  | supportsStructuredStrategy model strategy = Right strategy
  | otherwise = Left (UnsupportedStructuredStrategy strategy)

-- | Whether a model offers a structured-output strategy.
supportsStructuredStrategy :: ChatModel -> StructuredStrategy -> Bool
supportsStructuredStrategy model strategy =
  case strategy of
    StructuredToolCall -> chatModelSupportsTools model
    StructuredJsonMode -> listed
    StructuredJsonSchema -> listed
  where
    listed =
      chatModelSupportsTools model
        && isJust (chatModelStructuredCall model)
        && strategy `elem` chatModelStructuredStrategies model

-- | Run the native stream loop of a model.
--
-- The call opens one run with the configuration and the model tags and
-- metadata, then walks the provider chunks. A provider failure is reported on
-- the run with the chunks already processed and rethrown. A stream that
-- produced no chunk reports 'NoGenerationChunks' and fails. On success the
-- final chunk list, including the appended empty last chunk, is reported as
-- new-token events and as the end of the run.
streamWithCallbacks ::
  ChatModel ->
  (GenerateRequest -> IO [ChatGenerationChunk]) ->
  ModelInput ->
  CallOptions ->
  IO [MessageChunk]
streamWithCallbacks model stream input options = do
  let config = callConfig options
      configuredManager = configCallbackManager config
      manager =
        configuredManager
          { managerTags = managerTags configuredManager <> baseTags (chatModelBase model)
          , managerMetadata =
              Map.union
                (baseMetadata (chatModelBase model))
                (managerMetadata configuredManager)
          }
      startOpts =
        defaultStartOptions
          { startRunId = rcRunId config
          , startInvocationParams = invocationParameters model options
          , startOptions = callOptionValues options
          , startBatchSize = 1
          }
      messages = modelInputMessages input
      formattedMessages = formatForTracing messages
  runManagers <-
    onChatModelStart
      manager
      startOpts
      (modelDescription model)
      [formattedMessages]
      [[bufferedPrompt formattedMessages]]
  case runManagers of
    [] -> throwIO (userError "streamChatModel: the callbacks layer opened no run")
    (runManager : _) -> do
      let runIdentifier = deriveRunMessageId (runManagerId runManager)
      providerOutcome <-
        try (stream (streamRequest model input options)) ::
          IO (Either SomeException [ChatGenerationChunk])
      case providerOutcome of
        Left failure -> do
          llmError runManager failure (Just (streamLlmResponse []))
          throwIO failure
        Right providerChunks -> do
          (processedChunks, providerIdentifier) <-
            collectStreamChunks model runIdentifier runManager providerChunks
          if null processedChunks
            then do
              let failure = NoGenerationChunks
              llmError runManager (toException failure) (Just (streamLlmResponse []))
              throwIO failure
            else do
              let generationChunks =
                    appendLastChunk providerIdentifier runIdentifier processedChunks
                  appendedChunks = drop (length processedChunks) generationChunks
              forM_ appendedChunks $ \generationChunk ->
                let chunk = chatGenerationChunkMessage generationChunk
                 in llmNewToken runManager (messageChunkText chunk) (Just chunk)
              llmEnd runManager (streamLlmResponse generationChunks)
              pure (map chatGenerationChunkMessage generationChunks)

-- | The generation request of a streaming call.
streamRequest :: ChatModel -> ModelInput -> CallOptions -> GenerateRequest
streamRequest model input options =
  GenerateRequest
    { generateMessages = modelInputMessages input
    , generateStop = callStop options
    , generateParams = callParams options
    , generateTools = effectiveTools model options
    , generateToolChoice = effectiveToolChoice model options
    }

-- | Turn a generated assistant message into one assistant message chunk.
chunkOfMessage :: AIMessage -> AIMessageChunk
chunkOfMessage message =
  AIMessageChunk
    { aiChunkMessage = message
    , aiChunkToolCallChunks = []
    , aiChunkPosition = Nothing
    }

-- | Process the provider chunks of a stream in order.
--
-- The first provider identifier seen is carried to the later chunks that carry
-- no identifier, following the Python loop. A chunk without an identifier
-- receives the carried provider identifier or the run-derived identifier; a
-- chunk that already carries one keeps it. The generation info of each chunk
-- is copied into its response metadata and the standard output version
-- rewrites the content. A provider failure while a chunk is forced is reported
-- with 'llmError' together with the chunks received so far, then is rethrown.
collectStreamChunks ::
  ChatModel ->
  Text ->
  RunManager ->
  [ChatGenerationChunk] ->
  IO ([ChatGenerationChunk], Maybe Text)
collectStreamChunks model runIdentifier runManager = go Nothing (-1, "") []
  where
    version = outputVersionOf model
    go providerIdentifier indexState completed chunks = do
      outcome <-
        try
          ( nextProcessedChunk
              runIdentifier
              version
              providerIdentifier
              indexState
              chunks
          ) ::
          IO
            ( Either
                SomeException
                ( Maybe
                    ( ChatGenerationChunk
                    , Maybe Text
                    , (Int, Text)
                    , [ChatGenerationChunk]
                    )
                )
            )
      case outcome of
        Left failure -> do
          llmError
            runManager
            failure
            (Just (streamLlmResponse (reverse completed)))
          throwIO failure
        Right Nothing -> pure (reverse completed, providerIdentifier)
        Right (Just (processedChunk, nextProviderIdentifier, nextIndexState, rest)) -> do
          let chunk = chatGenerationChunkMessage processedChunk
          llmNewToken runManager (messageChunkText chunk) (Just chunk)
          go nextProviderIdentifier nextIndexState (processedChunk : completed) rest

-- | Force and process the next provider chunk of a stream.
--
-- The list spine and the processed chunk are forced inside the caller's
-- exception handler, so a provider that yields one chunk and then raises
-- reports only the chunks it delivered. The block index state is threaded
-- through the chunks so that an index increases when the block type changes
-- across chunk boundaries, as the Python stream loop does.
nextProcessedChunk ::
  Text ->
  OutputVersion ->
  Maybe Text ->
  (Int, Text) ->
  [ChatGenerationChunk] ->
  IO
    ( Maybe
        ( ChatGenerationChunk
        , Maybe Text
        , (Int, Text)
        , [ChatGenerationChunk]
        )
    )
nextProcessedChunk _ _ _ _ [] = pure Nothing
nextProcessedChunk runIdentifier version providerIdentifier indexState (chunk : rest) = do
  let (processedChunk, nextProviderIdentifier, nextIndexState) =
        processOneChunk runIdentifier version providerIdentifier indexState chunk
  _ <- evaluate processedChunk
  pure (Just (processedChunk, nextProviderIdentifier, nextIndexState, rest))

-- | Process one provider chunk with the identifier and output-version rules.
processOneChunk ::
  Text ->
  OutputVersion ->
  Maybe Text ->
  (Int, Text) ->
  ChatGenerationChunk ->
  (ChatGenerationChunk, Maybe Text, (Int, Text))
processOneChunk runIdentifier version providerIdentifier indexState chunk =
  let message = chatGenerationChunkMessage chunk
      providerId = case providerIdentifier of
        Just existing -> Just existing
        Nothing -> providerIdentifierOf message
      identifiedMessage = case messageChunkIdentifier message of
        Just _ -> message
        Nothing ->
          setMessageChunkIdentifier (maybe runIdentifier id providerId) message
      withMetadata = copyGenerationInfo chunk identifiedMessage
      (withVersion, nextIndexState) =
        applyOutputVersion version indexState withMetadata
      processedChunk = chunk {chatGenerationChunkMessage = withVersion}
   in (processedChunk, providerId, nextIndexState)

-- | The identifier of a message chunk, when it has one.
messageChunkIdentifier :: MessageChunk -> Maybe Text
messageChunkIdentifier = baseMessageId . messageChunkBase

-- | The provider identifier of a message chunk.
--
-- An identifier that starts with the generated @lc_@ or @lc_run-@ prefix is
-- not a provider identifier, following @_provider_message_id@.
providerIdentifierOf :: MessageChunk -> Maybe Text
providerIdentifierOf message =
  case messageChunkIdentifier message of
    Just identifier
      | not ("lc_run-" `Text.isPrefixOf` identifier)
      , not ("lc_" `Text.isPrefixOf` identifier) ->
          Just identifier
    _ -> Nothing

-- | Set the identifier of a message chunk.
setMessageChunkIdentifier :: Text -> MessageChunk -> MessageChunk
setMessageChunkIdentifier identifier =
  mapMessageChunkBase (setMessageId (Just identifier))

-- | Copy the generation info of a chunk into the response metadata.
--
-- The existing response metadata wins on a shared key, following
-- @_gen_info_and_msg_metadata@.
copyGenerationInfo :: ChatGenerationChunk -> MessageChunk -> MessageChunk
copyGenerationInfo chunk =
  mapMessageChunkBase $ \base ->
    setMessageResponseMetadata
      ( Map.union
          (baseMessageResponseMetadata base)
          (maybe Map.empty id (chatGenerationChunkInfo chunk))
      )
      base

-- | Read the common fields of a message chunk.
messageChunkBase :: MessageChunk -> BaseMessage
messageChunkBase (AIChunk chunk) = aiMessageBase (aiChunkMessage chunk)
messageChunkBase (HumanChunk chunk) = humanMessageBase (humanChunkMessage chunk)
messageChunkBase (SystemChunk chunk) = systemMessageBase (systemChunkMessage chunk)
messageChunkBase (ToolChunk chunk) = toolMessageBase (toolChunkMessage chunk)
messageChunkBase (ChatChunk chunk) = chatMessageBase (chatChunkMessage chunk)
messageChunkBase (FunctionChunk chunk) = functionMessageBase (functionChunkMessage chunk)

-- | Replace the common fields of a message chunk.
setMessageChunkBase :: BaseMessage -> MessageChunk -> MessageChunk
setMessageChunkBase base (AIChunk chunk) =
  AIChunk
    chunk
      { aiChunkMessage =
          (aiChunkMessage chunk) {aiMessageBase = base}
      }
setMessageChunkBase base (HumanChunk chunk) =
  HumanChunk
    chunk
      { humanChunkMessage =
          (humanChunkMessage chunk) {humanMessageBase = base}
      }
setMessageChunkBase base (SystemChunk chunk) =
  SystemChunk
    chunk
      { systemChunkMessage =
          (systemChunkMessage chunk) {systemMessageBase = base}
      }
setMessageChunkBase base (ToolChunk chunk) =
  ToolChunk
    chunk
      { toolChunkMessage =
          (toolChunkMessage chunk) {toolMessageBase = base}
      }
setMessageChunkBase base (ChatChunk chunk) =
  ChatChunk
    chunk
      { chatChunkMessage =
          (chatChunkMessage chunk) {chatMessageBase = base}
      }
setMessageChunkBase base (FunctionChunk chunk) =
  FunctionChunk
    chunk
      { functionChunkMessage =
          (functionChunkMessage chunk) {functionMessageBase = base}
      }

-- | Apply a function to the common fields of a message chunk.
mapMessageChunkBase :: (BaseMessage -> BaseMessage) -> MessageChunk -> MessageChunk
mapMessageChunkBase apply message =
  setMessageChunkBase (apply (messageChunkBase message)) message

-- | Rewrite a message chunk for the output version of the model.
--
-- The provider version is the identity. The standard version replaces the
-- content with its standard blocks, records @output_version = v1@ in the
-- response metadata and gives every block an index that increases each time
-- the block type changes. The running index and block type are threaded
-- through the stream so a type change is seen across chunk boundaries; an
-- existing index is left alone. The returned state is the state after the
-- chunk.
applyOutputVersion ::
  OutputVersion ->
  (Int, Text) ->
  MessageChunk ->
  (MessageChunk, (Int, Text))
applyOutputVersion ContentProviderVersion state message = (message, state)
applyOutputVersion ContentStandardVersion state message =
  let (base, nextState) =
        indexedStandardContent state (messageChunkBase message)
   in (setMessageChunkBase base message, nextState)

-- | Rewrite the common fields of a message for the standard output version and
-- index its blocks with the running state.
indexedStandardContent ::
  (Int, Text) ->
  BaseMessage ->
  (BaseMessage, (Int, Text))
indexedStandardContent state base =
  let (blocks, nextState) =
        indexContentBlocks
          state
          (contentToStandardBlocks (baseMessageContent base))
   in ( setMessageContent (BlockContent blocks) (standardContentBase base)
      , nextState
      )

-- | Rewrite the common fields of a message for the standard output version.
--
-- The content becomes its standard content blocks and the response metadata
-- records @output_version = v1@. No block index is added, following the
-- non-streaming invoke path of the Python model.
standardContentBase :: BaseMessage -> BaseMessage
standardContentBase base =
  setMessageResponseMetadata
    ( Map.insert
        "output_version"
        (String "v1")
        (baseMessageResponseMetadata base)
    )
    ( setMessageContent
        (BlockContent (contentToStandardBlocks (baseMessageContent base)))
        base
    )

-- | Convert content to the standard content blocks of the @v1@ version.
contentToStandardBlocks :: Content -> [ContentBlock]
contentToStandardBlocks (TextContent text)
  | Text.null text = []
  | otherwise = [contentBlockFromValue (textBlock text)]
contentToStandardBlocks (BlockContent blocks) =
  map (contentBlockFromValue . standardBlock . contentBlockToValue) blocks

-- | Build the standard text block.
textBlock :: Text -> Value
textBlock text =
  Object
    ( KeyMap.fromList
        [ ("type", String "text")
        , ("text", String text)
        ]
    )

-- | Convert one content block to its standard form.
--
-- A known block type without a legacy @source_type@ is kept as is; a string and
-- any other value become a text block or a @non_standard@ wrapper.
standardBlock :: Value -> Value
standardBlock (Object object)
  | Just blockType <- lookupString "type" object
  , blockType `elem` knownBlockTypes
  , not (KeyMap.member "source_type" object) =
      Object object
  | otherwise = nonStandardBlock (Object object)
standardBlock (String text) = textBlock text
standardBlock value = nonStandardBlock value

-- | Wrap a value that is not a standard content block.
nonStandardBlock :: Value -> Value
nonStandardBlock value =
  Object
    ( KeyMap.fromList
        [ ("type", String "non_standard")
        , ("value", value)
        ]
    )

-- | The block types declared by the @v1@ message content of langchain-core.
knownBlockTypes :: [Text]
knownBlockTypes =
  [ "text"
  , "reasoning"
  , "refusal"
  , "tool_call"
  , "invalid_tool_call"
  , "tool_call_chunk"
  , "image"
  , "audio"
  , "file"
  , "text-plain"
  , "video"
  , "server_tool_call"
  , "server_tool_call_chunk"
  , "server_tool_result"
  , "non_standard"
  ]

-- | Give every streamed content block an index.
--
-- The index starts at minus one with an empty block type. It increases each
-- time the block type changes and is only written when the block has none,
-- following the Python stream loop. The block type that was seen last and the
-- current index are returned so the caller can thread them through the stream.
indexContentBlocks :: (Int, Text) -> [ContentBlock] -> ([ContentBlock], (Int, Text))
indexContentBlocks initialState blocks =
  let (indexed, nextState) = go initialState (map contentBlockToValue blocks)
   in (map contentBlockFromValue indexed, nextState)
  where
    go state [] = ([], state)
    go state@(index, indexType) (block : rest) =
      case block of
        Object object ->
          let blockType = maybe "" id (lookupString "type" object)
              (nextIndex, nextType)
                | blockType /= indexType = (index + 1, blockType)
                | otherwise = (index, indexType)
              indexed =
                if KeyMap.member "index" object
                  then block
                  else Object (KeyMap.insert "index" (toJSON nextIndex) object)
              (indexedRest, finalState) = go (nextIndex, nextType) rest
           in (indexed : indexedRest, finalState)
        _ ->
          let (indexedRest, finalState) = go state rest
           in (block : indexedRest, finalState)

-- | Append the final empty chunk of a stream when the provider did not mark a
-- last chunk.
--
-- The chunk carries the carried provider identifier or the run-derived
-- identifier and its content has the same arm as the last provider chunk, as
-- the Python stream does.
appendLastChunk ::
  Maybe Text ->
  Text ->
  [ChatGenerationChunk] ->
  [ChatGenerationChunk]
appendLastChunk providerIdentifier runIdentifier chunks =
  case reverse chunks of
    (lastChunk : _) ->
      case chatGenerationChunkMessage lastChunk of
        AIChunk assistant ->
          case aiChunkPosition assistant of
            Just _ -> chunks
            Nothing ->
              chunks
                <> [ ChatGenerationChunk
                       (AIChunk (emptyLastChunk (baseMessageContent (aiMessageBase (aiChunkMessage assistant)))))
                       Nothing
                   ]
        _ -> chunks
    [] -> chunks
  where
    identifier = maybe runIdentifier id providerIdentifier
    emptyLastChunk content =
      let emptyMessage = aiMessage (emptyContentFor content)
       in AIMessageChunk
            { aiChunkMessage =
                emptyMessage
                  { aiMessageBase =
                      setMessageId (Just identifier) (aiMessageBase emptyMessage)
                  }
            , aiChunkToolCallChunks = []
            , aiChunkPosition = Just ChunkLast
            }

-- | The empty content of the final chunk, in the arm of the last chunk.
emptyContentFor :: Content -> Content
emptyContentFor (BlockContent _) = BlockContent []
emptyContentFor (TextContent _) = TextContent ""

-- | The run-derived identifier of a streamed message.
deriveRunMessageId :: RunId -> Text
deriveRunMessageId runId = "lc_run-" <> unRunId runId

-- | The text of one message chunk.
messageChunkText :: MessageChunk -> Text
messageChunkText = messageText . messageOfChunk

-- | The end response of a streamed call.
--
-- The streamed chunks merge into one generation, which is the single candidate
-- of the single prompt of an 'LLMResult'. The response is built from that
-- result with 'llmResponseOfLLMResult'.
streamLlmResponse :: [ChatGenerationChunk] -> LlmResponse
streamLlmResponse chunks =
  llmResponseOfLLMResult $
    case mergeChatGenerationChunks chunks of
      Right (Just merged) ->
        LLMResult
          { llmResultGenerations =
              [ [ ChatGenerationValue
                    ( chatGeneration
                        (messageOfChunk (chatGenerationChunkMessage merged))
                        (chatGenerationChunkInfo merged)
                    )
                ]
              ]
          , llmResultOutput = Nothing
          , llmResultRun = Nothing
          }
      _ -> LLMResult [] Nothing Nothing

-- | Convert one message chunk to the message of the same type.
messageOfChunk :: MessageChunk -> Message
messageOfChunk (AIChunk chunk) = MessageAI (aiChunkMessage chunk)
messageOfChunk (HumanChunk chunk) = MessageHuman (humanChunkMessage chunk)
messageOfChunk (SystemChunk chunk) = MessageSystem (systemChunkMessage chunk)
messageOfChunk (ToolChunk chunk) = MessageTool (toolChunkMessage chunk)
messageOfChunk (ChatChunk chunk) = MessageChat (chatChunkMessage chunk)
messageOfChunk (FunctionChunk chunk) = MessageFunction (functionChunkMessage chunk)

-- | The message of one candidate generation.
candidateMessage :: GenerationValue -> Message
candidateMessage (ChatGenerationValue generation) =
  chatGenerationMessage generation
candidateMessage (PlainGeneration generation) =
  MessageAI (aiMessage (TextContent (generationText generation)))

-- | Run a chat model call over one or more model inputs.
--
-- Every input is converted to a message list with 'modelInputMessages' and the
-- lists are passed to 'generateChatModel' in order, so a text becomes one human
-- message and a message list is used unchanged.
generatePromptChatModel :: ChatModel -> [ModelInput] -> CallOptions -> IO LLMResult
generatePromptChatModel model inputs options =
  generateChatModel model (map modelInputMessages inputs) options

-- | Run one model call through the cache path.
--
-- The cache setting is resolved first: 'CacheDisabled' never reads or writes a
-- cache, 'CacheCustom' uses the supplied cache, 'CacheDefault' uses the
-- process-wide cache when one is set, and 'CacheGlobal' requires the
-- process-wide cache and fails with 'AskedToCacheWithoutCache' when it is
-- absent. A lookup miss acquires one rate-limiter token before the model is
-- called, and the generated candidates are written back only after the call
-- succeeds. A hit returns the stored candidates as a 'ChatResult' without
-- calling the model or consuming a token.
generateWithCache :: ChatModel -> [Message] -> CallOptions -> IO ChatResult
generateWithCache model messages options = do
  resolvedCache <- resolveCallCache model
  case resolvedCache of
    Nothing -> runProvider
    Just cache -> do
      let promptKey = cachePromptKey messages
          modelKey = cacheModelKey model options
      cached <- cacheLookup cache promptKey modelKey
      case cached of
        Just generations -> pure (cachedChatResult generations)
        Nothing -> do
          result <- runProvider
          cacheUpdate
            cache
            promptKey
            modelKey
            (map ChatGenerationValue (chatResultGenerations result))
          pure result
  where
    runProvider = do
      acquireRateLimit model
      chatModelGenerate model request
    request =
      GenerateRequest
        { generateMessages = messages
        , generateStop = callStop options
        , generateParams = callParams options
        , generateTools = effectiveTools model options
        , generateToolChoice = effectiveToolChoice model options
        }

-- | Resolve the cache a call reads and writes.
--
-- A disabled setting answers 'Nothing', a custom setting answers its cache,
-- the default setting answers the process-wide cache when one is set and
-- 'Nothing' otherwise, and the global setting requires the process-wide cache
-- and fails with 'AskedToCacheWithoutCache' when it is absent.
resolveCallCache :: ChatModel -> IO (Maybe Cache)
resolveCallCache model =
  case baseCache (chatModelBase model) of
    CacheDisabled -> pure Nothing
    CacheCustom cache -> pure (Just cache)
    CacheDefault -> getLlmCache
    CacheGlobal -> do
      global <- getLlmCache
      case global of
        Just cache -> pure (Just cache)
        Nothing -> throwIO AskedToCacheWithoutCache

-- | Acquire one rate-limiter token before the model is called.
--
-- A model without a limiter calls the model at once. The acquire is blocking
-- and its answer is ignored, following the Python call path.
acquireRateLimit :: ChatModel -> IO ()
acquireRateLimit model =
  case chatModelRateLimiter model of
    Nothing -> pure ()
    Just limiter -> do
      _ <- rateLimiterAcquire limiter True
      pure ()

-- | Convert the generations stored in a cache into a chat result.
--
-- A chat generation is kept but has the total cost of its usage metadata set
-- to zero, because a cache hit does not spend tokens. A plain generation
-- becomes a chat generation whose assistant message holds the generation text
-- and whose generation info is the info of the plain generation, following
-- @_convert_cached_generations@. A cache hit carries no provider output.
cachedChatResult :: [GenerationValue] -> ChatResult
cachedChatResult generations =
  ChatResult
    { chatResultGenerations = map cachedGeneration generations
    , chatResultOutput = Nothing
    }
  where
    cachedGeneration (ChatGenerationValue generation) =
      zeroCachedGenerationCost generation
    cachedGeneration (PlainGeneration generation) =
      chatGeneration
        (MessageAI (aiMessage (TextContent (generationText generation))))
        (generationInfo generation)

-- | Zero the total token cost of a cached chat generation.
--
-- A cached assistant message may carry usage metadata: either a
-- @usage_metadata@ object in its response metadata or additional data, or the
-- usage fields at the top level of those maps. The total cost of a cache hit
-- is zero, so the @total_cost@ member is written as zero while the token counts
-- are kept. A message without usage metadata is returned unchanged.
zeroCachedGenerationCost :: ChatGeneration -> ChatGeneration
zeroCachedGenerationCost generation =
  case chatGenerationMessage generation of
    MessageAI message ->
      generation
        { chatGenerationMessage =
            MessageAI
              message
                { aiMessageBase = zeroBaseCost (aiMessageBase message)
                , aiUsageMetadata =
                    fmap
                      (\usage -> usage {usageTotalCost = Just 0})
                      (aiUsageMetadata message)
                }
        }
    _ -> generation

-- | Zero the total cost in the usage maps of a base message.
zeroBaseCost :: BaseMessage -> BaseMessage
zeroBaseCost base =
  setMessageAdditionalKwargs
    (zeroCostMap (baseMessageAdditionalKwargs base))
    ( setMessageResponseMetadata
        (zeroCostMap (baseMessageResponseMetadata base))
        base
    )

-- | Zero the total cost in one usage map.
--
-- A @usage_metadata@ member that is a JSON object receives a zero
-- @total_cost@. A map that holds the usage fields directly receives a zero
-- @total_cost@ as well. A map without usage information is returned unchanged.
zeroCostMap :: Map Text Value -> Map Text Value
zeroCostMap values =
  case Map.lookup "usage_metadata" values of
    Just (Object usage) ->
      Map.insert
        "usage_metadata"
        (Object (KeyMap.insert "total_cost" (toJSON (0 :: Int)) usage))
        values
    _
      | Map.member "total_cost" values ->
          Map.insert "total_cost" (toJSON (0 :: Int)) values
      | hasUsageFields values ->
          Map.insert "total_cost" (toJSON (0 :: Int)) values
      | otherwise -> values

-- | Whether a map holds the token fields of a usage metadata value.
hasUsageFields :: Map Text Value -> Bool
hasUsageFields values =
  any
    (`Map.member` values)
    ["input_tokens", "output_tokens", "total_tokens"]

-- | The prompt part of a cache key.
--
-- The key is the JSON dump of the messages with their identifiers removed, so
-- two messages that differ only by identifier share a key.
cachePromptKey :: [Message] -> Text
cachePromptKey messages =
  TextLazy.toStrict
    (TextLazyEncoding.decodeUtf8 (encode (map messageCacheJson messages)))

-- | The model-configuration part of a cache key.
--
-- The key is the JSON dump of the invocation parameters sorted by name. The
-- parameters are the identifying parameters, the model type, the stop words
-- and the call parameters; the rate limiter, the cache, the profile and the
-- other settings are absent.
cacheModelKey :: ChatModel -> CallOptions -> Text
cacheModelKey model options =
  TextLazy.toStrict
    ( TextLazyEncoding.decodeUtf8
        (encode (Map.toAscList (invocationParameters model options)))
    )

-- | The JSON form of one message for a cache key.
--
-- The identifier is left out so that a message and its copy with another
-- identifier share a key. The role, content, additional data, response
-- metadata, name and usage metadata are kept.
messageCacheJson :: Message -> Value
messageCacheJson message =
  Object
    ( KeyMap.fromList
        ( [ ("type", String (messageTypeName message))
          , ("content", contentToValue (messageContent message))
          , ("additional_kwargs", toJSON (baseMessageAdditionalKwargs base))
          , ("response_metadata", toJSON (baseMessageResponseMetadata base))
          , ("name", toJSON (baseMessageName base))
          ]
            <> maybe
              []
              (\usage -> [("usage_metadata", usageMetadataToValue usage)])
              (messageUsageMetadata message)
        )
    )
  where
    base = messageBase message

-- | Run one chat model call over one or more message lists.
--
-- The call computes the invocation parameters and the options, formats the
-- messages for tracing, builds one prompt string per list and reports a
-- chat-model start event. It then opens one run manager per prompt and calls
-- the generation operation of the model once per prompt. On success it reports
-- one end event per prompt with the response of that prompt and returns an
-- 'LLMResult' holding one generation list per prompt, the run information and
-- the combined provider output. On a failure it reports the failure with the
-- generations received so far and rethrows it.
generateChatModel :: ChatModel -> [[Message]] -> CallOptions -> IO LLMResult
generateChatModel model messageLists options = do
  let config = callConfig options
      configuredManager = configCallbackManager config
      manager =
        configuredManager
          { managerTags = managerTags configuredManager <> baseTags (chatModelBase model)
          , managerMetadata =
              Map.union
                (baseMetadata (chatModelBase model))
                (managerMetadata configuredManager)
          }
      startOpts =
        defaultStartOptions
          { startRunId = rcRunId config
          , startInvocationParams = invocationParameters model options
          , startOptions = callOptionValues options
          , startBatchSize = 1
          }
      formattedMessageLists = map formatForTracing messageLists
  runManagers <-
    onChatModelStart
      manager
      startOpts
      (modelDescription model)
      formattedMessageLists
      (map (\messages -> [bufferedPrompt messages]) formattedMessageLists)
  results <- generateResults model options runManagers messageLists
  forM_ (zip runManagers results) $ \(runManager, result) ->
    llmEnd runManager (llmResponseOfLLMResult (chatResultLLMResult result))
  pure
    LLMResult
      { llmResultGenerations =
          map (map ChatGenerationValue . chatResultGenerations) results
      , llmResultOutput =
          Just (chatModelCombineOutputs model (map chatResultOutput results))
      , llmResultRun = Just (map (RunInfo . runManagerId) runManagers)
      }

-- | Run the generation operation once per prompt, in order.
--
-- A failure reports the error on the run of the failing prompt together with
-- the results of the prompts that already completed, then is rethrown.
generateResults ::
  ChatModel ->
  CallOptions ->
  [RunManager] ->
  [[Message]] ->
  IO [ChatResult]
generateResults model options runManagers messageLists = go [] (zip runManagers messageLists)
  where
    version = outputVersionOf model
    go completed [] = pure (reverse completed)
    go completed ((runManager, messages) : rest) = do
      outcome <-
        try (generateWithCache model messages options) ::
          IO (Either SomeException ChatResult)
      case outcome of
        Left failure -> do
          llmError runManager failure (Just (partialResponse (reverse completed)))
          throwIO failure
        Right result -> go (rewriteChatResult version result : completed) rest

-- | Rewrite the generated messages of a result for the output version.
--
-- The provider version is the identity. The standard version replaces the
-- content of every generated message with its standard content blocks and
-- records @output_version = v1@ in its response metadata, following the
-- non-streaming branch of the Python model. The generation text is derived
-- again from the rewritten message.
rewriteChatResult :: OutputVersion -> ChatResult -> ChatResult
rewriteChatResult ContentProviderVersion result = result
rewriteChatResult ContentStandardVersion result =
  result
    { chatResultGenerations =
        map rewriteGeneration (chatResultGenerations result)
    }
  where
    rewriteGeneration generation =
      chatGeneration
        (mapMessageBase standardContentBase (chatGenerationMessage generation))
        (chatGenerationInfo generation)

-- | Apply a function to the common fields of a message.
mapMessageBase :: (BaseMessage -> BaseMessage) -> Message -> Message
mapMessageBase apply (MessageAI message) =
  MessageAI (message {aiMessageBase = apply (aiMessageBase message)})
mapMessageBase apply (MessageHuman message) =
  MessageHuman (message {humanMessageBase = apply (humanMessageBase message)})
mapMessageBase apply (MessageSystem message) =
  MessageSystem (message {systemMessageBase = apply (systemMessageBase message)})
mapMessageBase apply (MessageTool message) =
  MessageTool (message {toolMessageBase = apply (toolMessageBase message)})
mapMessageBase apply (MessageChat message) =
  MessageChat (message {chatMessageBase = apply (chatMessageBase message)})
mapMessageBase apply (MessageFunction message) =
  MessageFunction (message {functionMessageBase = apply (functionMessageBase message)})
mapMessageBase _ message@(MessageRemove _) = message

-- | The invocation parameters of a call.
--
-- The parameters are the identifying parameters of the model, its type, the
-- stop words, the call parameters and the effective tools and tool choice; a
-- later value overrides an earlier one. The tools and the choice are part of
-- the cache key, so two models bound to different tools cannot share an entry.
invocationParameters :: ChatModel -> CallOptions -> Map Text Value
invocationParameters model options =
  Map.unionsWith (\_ later -> later)
    ( [ chatModelIdentifyingParams model
      , Map.singleton "_type" (String (chatModelType model))
      , Map.singleton "stop" (toJSON (callStop options))
      , callParams options
      ]
        <> toolsParameters
    )
  where
    tools = effectiveTools model options
    choice = effectiveToolChoice model options
    toolsParameters =
      (if null tools then [] else [Map.singleton "tools" (toJSON tools)])
        <> maybe [] (\value -> [Map.singleton "tool_choice" (toJSON value)]) choice

-- | The options map of a call.
callOptionValues :: CallOptions -> Map Text Value
callOptionValues options =
  Map.singleton "stop" (toJSON (callStop options))

-- | The serialized description of a model.
--
-- The description holds the type name and the identifying parameters, which
-- is the information a tracer reads from the Python @_serialized@ value.
modelDescription :: ChatModel -> Value
modelDescription model =
  Object
    ( KeyMap.union
        ( KeyMap.fromList
            [ ("_type", String (chatModelType model))
            , ("name", String (chatModelType model))
            ]
        )
        ( KeyMap.fromList
            [ (Key.fromText key, value)
            | (key, value) <- Map.toList (chatModelIdentifyingParams model)
            ]
        )
    )

-- | The buffered form of one prompt.
bufferedPrompt :: [Message] -> Text
bufferedPrompt messages =
  either (const "") id (getBufferString defaultBufferOptions messages)

-- | Build the callback response of one model result.
--
-- The generation dimension of the result becomes one message list per prompt,
-- the provider output is kept as is and the raw member is the JSON form of the
-- result. This is the Python @LLMResult@ that @on_llm_end@ receives.
llmResponseOfLLMResult :: LLMResult -> LlmResponse
llmResponseOfLLMResult result =
  LlmResponse
    { llmResponseGenerations =
        map (map candidateMessage) (llmResultGenerations result)
    , llmResponseLlmOutput = llmResultOutput result
    , llmResponseRaw = llmResultJson result
    }

-- | The one-prompt result of a chat result.
--
-- The generations keep their kind, the provider output is carried over and the
-- result holds no run information, following the Python @flattened_outputs@
-- that a chat model reports at the end of a prompt.
chatResultLLMResult :: ChatResult -> LLMResult
chatResultLLMResult result =
  LLMResult
    { llmResultGenerations =
        [map ChatGenerationValue (chatResultGenerations result)]
    , llmResultOutput = chatResultOutput result
    , llmResultRun = Nothing
    }

-- | The JSON form of a result.
--
-- The value holds the generation lists, the provider output and the run
-- identifiers when the result carries them, which is the information the
-- Python @LLMResult@ exposes to a callback handler.
llmResultJson :: LLMResult -> Value
llmResultJson result =
  Object
    ( KeyMap.fromList
        ( [ ( "generations"
            , toJSON
                ( map
                    (map generationValueJson)
                    (llmResultGenerations result)
                )
            )
          , ("llm_output", maybe Null id (llmResultOutput result))
          ]
            <> runMember
        )
    )
  where
    runMember = case llmResultRun result of
      Nothing -> []
      Just runs ->
        [("run", toJSON (map (unRunId . runInfoRunId) runs))]

-- | The JSON form of one candidate generation.
generationValueJson :: GenerationValue -> Value
generationValueJson (PlainGeneration generation) =
  Object
    ( KeyMap.fromList
        [ ("text", String (generationText generation))
        , ("generation_info", maybe Null toJSON (generationInfo generation))
        , ("type", String "Generation")
        ]
    )
generationValueJson (ChatGenerationValue generation) =
  Object
    ( KeyMap.fromList
        [ ("message", messageCacheJson (chatGenerationMessage generation))
        , ("generation_info", maybe Null toJSON (chatGenerationInfo generation))
        , ("text", String (chatGenerationText generation))
        , ("type", String "ChatGeneration")
        ]
    )

-- | The partial response reported when a prompt fails.
--
-- The completed prompts keep their generations and the result carries no
-- provider output, following the partial result the Python model reports on
-- @on_llm_error@. The failed prompt itself produced no candidate.
partialResponse :: [ChatResult] -> LlmResponse
partialResponse results =
  llmResponseOfLLMResult
    LLMResult
      { llmResultGenerations =
          map (map ChatGenerationValue . chatResultGenerations) results
      , llmResultOutput = Nothing
      , llmResultRun = Nothing
      }

-- | Format a message list for tracing.
--
-- An image data block becomes the OpenAI image form, a file data block with a
-- @base64@ member becomes a @data@ member plus @source_type = base64@, and a
-- block with a single key and no @type@ gains a @type@ key naming that key.
formatForTracing :: [Message] -> [Message]
formatForTracing = map formatMessage

-- | Format one message for tracing.
formatMessage :: Message -> Message
formatMessage message = case message of
  MessageAI assistant ->
    MessageAI (assistant {aiMessageBase = formatBaseMessage (aiMessageBase assistant)})
  MessageHuman human ->
    MessageHuman (human {humanMessageBase = formatBaseMessage (humanMessageBase human)})
  MessageSystem system ->
    MessageSystem (system {systemMessageBase = formatBaseMessage (systemMessageBase system)})
  MessageTool tool ->
    MessageTool (tool {toolMessageBase = formatBaseMessage (toolMessageBase tool)})
  MessageChat chat ->
    MessageChat (chat {chatMessageBase = formatBaseMessage (chatMessageBase chat)})
  MessageFunction function ->
    MessageFunction
      (function {functionMessageBase = formatBaseMessage (functionMessageBase function)})
  MessageRemove _ -> message

-- | Format the common fields of one message for tracing.
formatBaseMessage :: BaseMessage -> BaseMessage
formatBaseMessage base =
  setMessageContent (formatContent (baseMessageContent base)) base

-- | Format one content for tracing.
formatContent :: Content -> Content
formatContent content = case content of
  TextContent _ -> content
  BlockContent blocks ->
    BlockContent
      (map (contentBlockFromValue . formatBlock . contentBlockToValue) blocks)

-- | Format one content block for tracing.
formatBlock :: Value -> Value
formatBlock block@(Object object)
  | lookupString "type" object == Just "image"
  , isDataBlock object
  , not (KeyMap.member "file_id" object)
  , lookupString "source_type" object /= Just "id" =
      Object (convertImageBlock object)
  | lookupString "type" object == Just "file"
  , isDataBlock object
  , KeyMap.member "base64" object =
      Object (convertFileBlock object)
  | KeyMap.size object == 1
  , not (KeyMap.member "type" object) =
      case KeyMap.toList object of
        [(key, value)] ->
          Object
            ( KeyMap.fromList
                [ ("type", String (Key.toText key))
                , (key, value)
                ]
            )
        _ -> block
  | otherwise = block
formatBlock block = block

-- | Whether a content block carries data.
isDataBlock :: KeyMap.KeyMap Value -> Bool
isDataBlock object =
  (typeIsData && hasDataMember) || sourceTypeHasData
  where
    typeIsData =
      lookupString "type" object
        `elem` map Just ["image", "file", "audio", "video", "text"]
    hasDataMember =
      any (`KeyMap.member` object) ["url", "base64", "file_id", "text"]
    sourceTypeHasData =
      case lookupString "source_type" object of
        Just "url" -> KeyMap.member "url" object
        Just "base64" -> KeyMap.member "data" object
        Just "id" -> KeyMap.member "id" object
        _ -> False

-- | Convert an image data block to the OpenAI form.
convertImageBlock :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
convertImageBlock object =
  case lookupString "url" object of
    Just url -> imageUrlBlock (String url)
    Nothing ->
      case lookupString "mime_type" object of
        Just mimeType ->
          imageUrlBlock
            ( String
                ( "data:"
                    <> mimeType
                    <> ";base64,"
                    <> encodedData
                )
            )
        Nothing -> object
  where
    encodedData =
      case lookupString "data" object of
        Just dataText -> dataText
        Nothing -> maybe "" id (lookupString "base64" object)

-- | Build the OpenAI image member of an image block.
imageUrlBlock :: Value -> KeyMap.KeyMap Value
imageUrlBlock url =
  KeyMap.fromList
    [ ("type", String "image_url")
    , ("image_url", Object (KeyMap.singleton "url" url))
    ]

-- | Convert a file data block to the @data@ plus @base64@ form.
convertFileBlock :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
convertFileBlock object =
  case KeyMap.lookup "base64" object of
    Just encoded ->
      KeyMap.insert
        "source_type"
        (String "base64")
        (KeyMap.insert "data" encoded (KeyMap.delete "base64" object))
    Nothing -> object

-- | Look a string member up in a JSON object.
lookupString :: Key -> KeyMap.KeyMap Value -> Maybe Text
lookupString key object = case KeyMap.lookup key object of
  Just (String value) -> Just value
  _ -> Nothing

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
