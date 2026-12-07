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
  , ChatModelStreamError (..)
  , defaultChatModel
  , simpleChatModel
  , newChatModel
  , outputVersionOf
  , modelInputMessages
  , invokeChatModel
  , batchChatModel
  , generatePromptChatModel
  , generateChatModel
  , shouldStream
  , streamChatModel
  , formatForTracing
  ) where

import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (forM, forM_)
import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Caches (CacheSetting (..))
import LangChain.Core.Callbacks.Base
  ( CallbackManager (..)
  , LlmResponse (..)
  )
import LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , configCallbackManager
  , configsForBatch
  , defaultRunnableConfig
  )
import LangChain.Core.Callbacks.Manager
  ( RunManager (..)
  , StartOptions (..)
  , defaultStartOptions
  , llmEnd
  , llmError
  , onChatModelStart
  )
import LangChain.Core.LanguageModels.Base
  ( BaseLanguageModel (..)
  , defaultBufferOptions
  )
import LangChain.Core.LanguageModels.ModelProfile (ModelProfile, warnModelProfile)
import LangChain.Core.Messages
  ( AIMessage (..)
  , AIMessageChunk (..)
  , BaseMessage (..)
  , Content (..)
  , HumanMessage (..)
  , Message (..)
  , MessageChunk (..)
  , SystemMessage (..)
  , aiMessage
  , getBufferString
  , humanMessage
  )
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , chatGeneration
  )
import LangChain.Core.Outputs.ChatResult
  ( ChatResult (..)
  , GenerationValue (..)
  )
import LangChain.Core.Outputs.Generation (generationText)
import LangChain.Core.Outputs.LLMResult (LLMResult (..))
import LangChain.Core.Outputs.RunInfo (RunInfo (..))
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
-- The options carry the configuration of the run, the stop words that cut the
-- provider output and the call parameters the provider reads.
data CallOptions = CallOptions
  { callConfig :: !RunnableConfig
  -- ^ The configuration of the call: its run identifier, tags, metadata and
  -- callbacks.
  , callStop :: ![Text]
  -- ^ The stop words that cut the output at the first occurrence.
  , callParams :: !(Map Text Value)
  -- ^ The call parameters passed to the provider.
  }
  deriving stock (Eq, Show)

-- | The default call options: the default configuration, no stop words and no
-- call parameters.
defaultCallOptions :: CallOptions
defaultCallOptions = CallOptions defaultRunnableConfig [] Map.empty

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
-- Streaming needs a stream operation and a switch that allows it. A disabled
-- switch never uses the operation; a switch that skips it when tools are bound
-- currently allows it, because the call options do not carry tools yet.
shouldStream :: ChatModel -> CallOptions -> Bool
shouldStream model _options =
  case chatModelStream model of
    Nothing -> False
    Just _ ->
      case chatModelDisableStreaming model of
        StreamingAllowed -> True
        StreamingDisabled -> False
        StreamingDisabledWithTools -> True

-- | Stream one chat model call and yield its message chunks.
--
-- When the model supplies a stream operation and 'shouldStream' allows it, the
-- call yields one message chunk per provider chunk. Otherwise it falls back to
-- the non-streaming call: exactly one chunk holds the result of
-- 'invokeChatModel'. A fallback result that is not an assistant message fails
-- with 'StreamChunkNotAssistant'.
streamChatModel :: ChatModel -> ModelInput -> CallOptions -> IO [MessageChunk]
streamChatModel model input options =
  case chatModelStream model of
    Just stream
      | shouldStream model options ->
          map chatGenerationChunkMessage <$> stream (streamRequest model input options)
    _ -> fallbackChunk
  where
    fallbackChunk = do
      message <- invokeChatModel model input options
      case message of
        AI assistant -> pure [AIChunk (chunkOfMessage assistant)]
        _ -> throwIO StreamChunkNotAssistant

-- | The generation request of a streaming call.
streamRequest :: ChatModel -> ModelInput -> CallOptions -> GenerateRequest
streamRequest _ input options =
  GenerateRequest
    { generateMessages = modelInputMessages input
    , generateStop = callStop options
    , generateParams = callParams options
    }

-- | Turn a generated assistant message into one assistant message chunk.
chunkOfMessage :: AIMessage -> AIMessageChunk
chunkOfMessage message =
  AIMessageChunk
    { aiChunkMessage = message
    , aiChunkToolCallChunks = []
    , aiChunkPosition = Nothing
    }

-- | The message of one candidate generation.
candidateMessage :: GenerationValue -> Message
candidateMessage (ChatGenerationValue generation) =
  chatGenerationMessage generation
candidateMessage (PlainGeneration generation) =
  AI (aiMessage (TextContent (generationText generation)))

-- | Run a chat model call over one or more model inputs.
--
-- Every input is converted to a message list with 'modelInputMessages' and the
-- lists are passed to 'generateChatModel' in order, so a text becomes one human
-- message and a message list is used unchanged.
generatePromptChatModel :: ChatModel -> [ModelInput] -> CallOptions -> IO LLMResult
generatePromptChatModel model inputs options =
  generateChatModel model (map modelInputMessages inputs) options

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
          , startBatchSize = length messageLists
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
    llmEnd runManager (resultResponse result)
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
    go completed [] = pure (reverse completed)
    go completed ((runManager, messages) : rest) = do
      let request =
            GenerateRequest
              { generateMessages = messages
              , generateStop = callStop options
              , generateParams = callParams options
              }
      outcome <-
        try (chatModelGenerate model request) ::
          IO (Either SomeException ChatResult)
      case outcome of
        Left failure -> do
          llmError runManager failure (Just (partialResponse (reverse completed)))
          throwIO failure
        Right result -> go (result : completed) rest

-- | The invocation parameters of a call.
--
-- The parameters are the identifying parameters of the model, its type, the
-- stop words and the call parameters; a later value overrides an earlier one.
invocationParameters :: ChatModel -> CallOptions -> Map Text Value
invocationParameters model options =
  Map.unionsWith (\_ later -> later)
    [ chatModelIdentifyingParams model
    , Map.singleton "_type" (String (chatModelType model))
    , Map.singleton "stop" (toJSON (callStop options))
    , callParams options
    ]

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

-- | The response reported at the end of one prompt.
resultResponse :: ChatResult -> LlmResponse
resultResponse result =
  LlmResponse
    { llmResponseGenerations =
        [map chatGenerationMessage (chatResultGenerations result)]
    , llmResponseLlmOutput = chatResultOutput result
    , llmResponseRaw =
        Object
          ( KeyMap.insert
              "llm_output"
              (maybe Null id (chatResultOutput result))
              KeyMap.empty
          )
    }

-- | The partial response reported when a prompt fails.
partialResponse :: [ChatResult] -> LlmResponse
partialResponse results =
  LlmResponse
    { llmResponseGenerations =
        map
          (map chatGenerationMessage . chatResultGenerations)
          results
    , llmResponseLlmOutput = Nothing
    , llmResponseRaw = Object KeyMap.empty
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
  AI assistant ->
    AI (assistant {aiMessageBase = formatBaseMessage (aiMessageBase assistant)})
  Human human ->
    Human (human {humanMessageBase = formatBaseMessage (humanMessageBase human)})
  System system ->
    System (system {systemMessageBase = formatBaseMessage (systemMessageBase system)})

-- | Format the common fields of one message for tracing.
formatBaseMessage :: BaseMessage -> BaseMessage
formatBaseMessage base =
  base {baseMessageContent = formatContent (baseMessageContent base)}

-- | Format one content for tracing.
formatContent :: Content -> Content
formatContent content = case content of
  TextContent _ -> content
  BlockContent blocks -> BlockContent (map formatBlock blocks)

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
