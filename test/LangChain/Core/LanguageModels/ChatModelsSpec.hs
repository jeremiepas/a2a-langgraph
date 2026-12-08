module LangChain.Core.LanguageModels.ChatModelsSpec (spec) where

import Control.Exception (SomeException, displayException, finally)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.Clock (getMonotonicTime)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import LangChain.Core.Caches
  ( Cache (..)
  , CacheSetting (..)
  , newInMemoryCache
  )
import LangChain.Core.Globals (getLlmCache, setLlmCache)
import LangChain.Core.LanguageModels.Base (BaseLanguageModel (..))
import LangChain.Core.LanguageModels.ChatModels
  ( CallOptions (..)
  , ChatModel (..)
  , ChatModelError (..)
  , ChatModelStreamError (..)
  , GenerateRequest (..)
  , ModelInput (..)
  , OutputVersion (..)
  , StreamingSwitch (..)
  , StructuredOutput (..)
  , StructuredStrategy (..)
  , ToolChoice (..)
  , ToolDefinition (..)
  , cacheModelKey
  , cachePromptKey
  , defaultCallOptions
  , defaultChatModel
  , batchChatModel
  , bindTools
  , defaultGenerateRequest
  , formatForTracing
  , generateChatModel
  , generatePromptChatModel
  , invokeChatModel
  , modelInputMessages
  , newChatModel
  , outputVersionOf
  , requireStructuredStrategy
  , simpleChatModel
  , streamChatModel
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , LlmResponse (..)
  , RunId (..)
  , addHandler
  , defaultHandlerIgnore
  , emptyManager
  , RunnableConfig (..)
  , defaultRunnableConfig
  , AIMessage (..)
  , AIMessageChunk (..)
  , ChunkPosition (..)
  , Content (..)
  , HumanMessage (..)
  , HumanMessageChunk (..)
  , Message (..)
  , MessageChunk (..)
  , MessageLike (..)
  , UsageMetadata (..)
  , aiMessage
  , aiMessageChunk
  , humanMessage
  , messageBase
  , messageContent
  , messageUsageMetadata
  , systemMessage
  )
import LangChain.Core.Messages.Base (BaseMessage (messageId, messageResponseMetadata))
import LangChain.Core.Messages.Content (contentBlockFromValue)
import LangChain.Core.LanguageModels.ModelProfile
  ( ModelProfile (..)
  , modelProfileWarning
  )
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , ChatGenerationChunk (..)
  , chatGeneration
  )
import LangChain.Core.Outputs.ChatResult (ChatResult (..), GenerationValue (..))
import LangChain.Core.Outputs.Generation (Generation (..))
import LangChain.Core.Outputs.LLMResult (LLMResult (..))
import LangChain.Core.RateLimiters (RateLimiterOptions (..), newInMemoryRateLimiter)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (hClose, hFlush, openBinaryTempFile, stderr)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  , shouldThrow
  )

-- | The tests of the chat model record and its constructors.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.ChatModels" $ do
  it "converts a ModelText into one human message and keeps ModelMessages unchanged" $ do
    modelInputMessages (ModelText "hello")
      `shouldBe` [MessageHuman (humanMessage (TextContent "hello"))]
    modelInputMessages (ModelMessages testMessages)
      `shouldBe` testMessages

  it "converts a ModelMessageLikes with messages, texts and role pairs" $ do
    let assistant = MessageAI (aiMessage (TextContent "answer"))
    modelInputMessages
      ( ModelMessageLikes
          [ LikeText "hello"
          , LikeMessage assistant
          , LikePair "system" (TextContent "rules")
          ]
      )
      `shouldBe` [ MessageHuman (humanMessage (TextContent "hello"))
                 , assistant
                 , MessageSystem (systemMessage (TextContent "rules"))
                 ]

  it "builds a record with simpleChatModel and generates the expected ChatResult" $ do
    let message = MessageAI (aiMessage (TextContent "hello"))
        model = simpleChatModel "simple" (\_ -> pure message)
    chatModelType model `shouldBe` "simple"
    isNothing (chatModelStream model) `shouldBe` True
    chatModelDisableStreaming model `shouldBe` StreamingAllowed
    chatModelOutputVersion model `shouldBe` Nothing
    result <- chatModelGenerate model defaultGenerateRequest
    result
      `shouldBe` ChatResult
        { chatResultGenerations = [chatGeneration message Nothing]
        , chatResultOutput = Nothing
        }

  it "defaults the call and generation requests to empty values" $ do
    defaultCallOptions
      `shouldBe` CallOptions defaultRunnableConfig [] Map.empty [] Nothing
    defaultGenerateRequest
      `shouldBe` GenerateRequest [] [] Map.empty [] Nothing

  it "A bound schema reaches the model as one tool requiring any call: passes one DefinitionSchema tool named Answer and ChoiceAny to the recording model" $ do
    toolsRef <- newIORef []
    choiceRef <- newIORef Nothing
    let schema =
          object
            [ "title" .= ("Answer" :: Text)
            , "type" .= ("object" :: Text)
            ]
        model =
          ( simpleChatModel "test" $ \request -> do
              modifyIORef' toolsRef (const (generateTools request))
              modifyIORef' choiceRef (const (generateToolChoice request))
              pure (MessageAI (aiMessage (TextContent "hello")))
          )
            { chatModelSupportsTools = True
            }
    case bindTools model [DefinitionSchema schema] ChoiceAny of
      Left failure ->
        expectationFailure ("unexpected binding failure: " <> show failure)
      Right bound -> do
        message <- invokeChatModel bound (ModelText "hello") defaultCallOptions
        message `shouldBe` MessageAI (aiMessage (TextContent "hello"))
        tools <- readIORef toolsRef
        tools `shouldBe` [DefinitionSchema schema]
        case tools of
          [DefinitionSchema (Object boundSchema)] ->
            KeyMap.lookup "title" boundSchema
              `shouldBe` Just (toJSON ("Answer" :: Text))
          _ -> expectationFailure "expected one DefinitionSchema tool"
        choice <- readIORef choiceRef
        choice `shouldBe` Just ChoiceAny

  it "fails with BindToolsNotImplemented for a model without tool support and leaves it usable without tools" $ do
    let schema = object ["title" .= ("Answer" :: Text)]
        model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "hello"))))
    case bindTools model [DefinitionSchema schema] ChoiceAny of
      Left failure -> failure `shouldBe` BindToolsNotImplemented
      Right _ -> expectationFailure "expected BindToolsNotImplemented"
    message <- invokeChatModel model (ModelText "hello") defaultCallOptions
    message `shouldBe` MessageAI (aiMessage (TextContent "hello"))

  it "Invoking a text returns an assistant message: returns an assistant message hello when the text hello is invoked" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "hello"))))
    message <- invokeChatModel model (ModelText "hello") defaultCallOptions
    message `shouldBe` MessageAI (aiMessage (TextContent "hello"))

  it "passes a text input as one human message to the provider" $ do
    requestsRef <- newIORef []
    let model =
          simpleChatModel "test" $ \request -> do
            modifyIORef' requestsRef (generateMessages request :)
            pure (MessageAI (aiMessage (TextContent "hello")))
    _ <- invokeChatModel model (ModelText "hello") defaultCallOptions
    requests <- reverse <$> readIORef requestsRef
    requests
      `shouldBe` [[MessageHuman (humanMessage (TextContent "hello"))]]

  it "passes the stop words to the provider and cuts the output at the first one" $ do
    stopsRef <- newIORef []
    let model =
          simpleChatModel "test" $ \request -> do
            modifyIORef' stopsRef (generateStop request :)
            pure
              ( MessageAI
                  ( aiMessage
                      ( TextContent
                          (cutAtFirstStop (generateStop request) "hello world")
                      )
                  )
              )
        options = defaultCallOptions {callStop = [" world", " hello"]}
    message <- invokeChatModel model (ModelText "hello world") options
    message `shouldBe` MessageAI (aiMessage (TextContent "hello"))
    stops <- reverse <$> readIORef stopsRef
    stops `shouldBe` [[" world", " hello"]]

  it "generates one result list per input with generatePromptChatModel" $ do
    requestsRef <- newIORef []
    let model =
          simpleChatModel "test" $ \request -> do
            modifyIORef' requestsRef (generateMessages request :)
            pure (MessageAI (aiMessage (TextContent "reply")))
    result <-
      generatePromptChatModel
        model
        [ModelText "first", ModelText "second"]
        defaultCallOptions
    requests <- reverse <$> readIORef requestsRef
    requests
      `shouldBe` [ [MessageHuman (humanMessage (TextContent "first"))]
                 , [MessageHuman (humanMessage (TextContent "second"))]
                 ]
    map (map candidateContent) (llmResultGenerations result)
      `shouldBe` [[Just "reply"], [Just "reply"]]

  it "A batch reports one run of batch size one per input: records two runs of batch size one for the two message lists" $ do
    eventsRef <- newIORef []
    counterRef <- newIORef (0 :: Int)
    let responses = map (Text.pack . show) ([0 .. 99] :: [Int])
        model =
          simpleChatModel "test" $ \_ -> do
            index <-
              atomicModifyIORef' counterRef (\current -> (current + 1, current))
            pure
              ( MessageAI
                  ( aiMessage
                      (TextContent (responses !! (index `mod` length responses)))
                  )
              )
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
        options = defaultCallOptions {callConfig = config}
        firstPrompt =
          [ MessageSystem (systemMessage (TextContent "You are a test user."))
          , MessageHuman (humanMessage (TextContent "Hello, I am a test user."))
          ]
        secondPrompt =
          [ MessageSystem (systemMessage (TextContent "You are a test user."))
          , MessageHuman (humanMessage (TextContent "Hello, I not a test user."))
          ]
    messages <-
      batchChatModel
        model
        [ModelMessages firstPrompt, ModelMessages secondPrompt]
        options
    map messageContent messages
      `shouldBe` [TextContent "0", TextContent "1"]
    events <- reverse <$> readIORef eventsRef
    let starts =
          [ (eventRunId meta, batchSize)
          | EvChatModelStart meta _ _ _ _ _ batchSize <- events
          ]
        ends = [() | EvLlmEnd _ _ <- events]
    length starts `shouldBe` 2
    map snd starts `shouldBe` [1, 1]
    length (nub (map fst starts)) `shouldBe` 2
    length ends `shouldBe` 2

  it "reports batch size one for every prompt of a multi-prompt generate" $ do
    eventsRef <- newIORef []
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "reply"))))
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
        options = defaultCallOptions {callConfig = config}
        prompt = [MessageHuman (humanMessage (TextContent "hello"))]
    _ <- generateChatModel model [prompt, prompt] options
    events <- reverse <$> readIORef eventsRef
    [batchSize | EvChatModelStart _ _ _ _ _ _ batchSize <- events]
      `shouldBe` [1, 1]

  it "A model with no stream operation falls back to one chunk: streams one chunk whose content is invoke for a model that only generates" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
    chunks <- streamChatModel model (ModelText "hello") defaultCallOptions
    chunks `shouldBe` [AIChunk (aiMessageChunk (TextContent "invoke"))]

  it "A model without a stream operation still streams one chunk: yields one chunk whose content is invoke when the model has no stream operation" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
    chunks <- streamChatModel model (ModelMessages []) defaultCallOptions
    chunks `shouldBe` [AIChunk (aiMessageChunk (TextContent "invoke"))]

  it "A stream ends with an empty last chunk: yields hello, space and world then one empty chunk marked last, all with one identifier" $ do
    let providerChunk content =
          ChatGenerationChunk (AIChunk (aiMessageChunk content)) Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream =
                Just
                  ( \_ ->
                      pure
                        [ providerChunk (TextContent "hello")
                        , providerChunk (TextContent " ")
                        , providerChunk (TextContent "world")
                        ]
                  )
            }
    chunks <- streamChatModel model (ModelText "hello world") defaultCallOptions
    map messageChunkContent chunks
      `shouldBe` [ TextContent "hello"
                 , TextContent " "
                 , TextContent "world"
                 , TextContent ""
                 ]
    case reverse chunks of
      (AIChunk finalChunk : _) ->
        aiChunkPosition finalChunk `shouldBe` Just ChunkLast
      _ -> expectationFailure "expected an assistant chunk at the end"
    let identifiers = map messageChunkIdentifier chunks
    length (nub identifiers) `shouldBe` 1
    mapM_ (`shouldSatisfy` isJust) identifiers

  it "copies the generation info into the response metadata of every chunk" $ do
    let info =
          Just
            (Map.fromList [("finish_reason", toJSON ("stop" :: Text))])
        chunk =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "hello")))
            info
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream = Just (\_ -> pure [chunk])
            }
    chunks <- streamChatModel model (ModelText "hello") defaultCallOptions
    case chunks of
      (AIChunk firstChunk : _) ->
        Map.lookup
          "finish_reason"
          (messageResponseMetadata (aiMessageBase (aiChunkMessage firstChunk)))
          `shouldBe` Just (toJSON ("stop" :: Text))
      _ -> expectationFailure "expected an assistant chunk at the start"

  it "uses the provider identifier when present and the run identifier otherwise" $ do
    let providerChunks =
          [ ChatGenerationChunk
              ( withMessageIdentifier
                  "provider-id"
                  (AIChunk (aiMessageChunk (TextContent "hello")))
              )
              Nothing
          , ChatGenerationChunk
              (AIChunk (aiMessageChunk (TextContent " world")))
              Nothing
          ]
        providerModel =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream = Just (\_ -> pure providerChunks)
            }
        runModel =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream =
                Just
                  ( \_ ->
                      pure
                        [ ChatGenerationChunk
                            (AIChunk (aiMessageChunk (TextContent "hello")))
                            Nothing
                        ]
                  )
            }
        config = defaultRunnableConfig {rcRunId = Just (RunId "run-1")}
    providerResult <-
      streamChatModel providerModel (ModelText "hello world") defaultCallOptions
    map messageChunkIdentifier providerResult
      `shouldBe` [Just "provider-id", Just "provider-id", Just "provider-id"]
    runResult <-
      streamChatModel
        runModel
        (ModelText "hello")
        defaultCallOptions {callConfig = config}
    map messageChunkIdentifier runResult
      `shouldBe` [Just "lc_run-run-1", Just "lc_run-run-1"]

  it "gives a default streamed message exactly one lc_run- prefix" $ do
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "hello")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream = Just (\_ -> pure [streamed])
            }
    chunks <- streamChatModel model (ModelText "hello") defaultCallOptions
    case map messageChunkIdentifier chunks of
      (Just identifier : _) -> do
        identifier `shouldSatisfy` Text.isPrefixOf "lc_run-"
        Text.count "lc_run-" identifier `shouldBe` 1
      _ -> expectationFailure "expected a run-derived identifier"

  it "reports llmError with the chunks received so far and rethrows" $ do
    eventsRef <- newIORef []
    let chunk =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "hello")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream =
                Just (\_ -> pure (chunk : error "provider failure"))
            }
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
    streamChatModel model (ModelText "hello") defaultCallOptions
      { callConfig = config
      }
      `shouldThrow` \failure ->
        "provider failure"
          `Text.isInfixOf` Text.pack (displayException (failure :: SomeException))
    events <- reverse <$> readIORef eventsRef
    case [response | EvLlmError _ _ response <- events] of
      [Just response] ->
        map (map messageContent) (llmResponseGenerations response)
          `shouldBe` [[TextContent "hello"]]
      _ -> expectationFailure "expected one llmError with the partial response"

  it "reports the new-token event of a chunk before a later chunk fails" $ do
    eventsRef <- newIORef []
    let chunk =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "hello")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream =
                Just (\_ -> pure (chunk : error "provider failure"))
            }
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
    streamChatModel model (ModelText "hello") defaultCallOptions
      { callConfig = config
      }
      `shouldThrow` \failure ->
        "provider failure"
          `Text.isInfixOf` Text.pack (displayException (failure :: SomeException))
    events <- reverse <$> readIORef eventsRef
    [token | EvLlmNewToken _ token _ <- events] `shouldBe` ["hello"]
    case [event | event <- events, isTokenOrError event] of
      [EvLlmNewToken _ token _, EvLlmError {}] -> token `shouldBe` "hello"
      _ -> expectationFailure "expected the new token before the error"

  it "fails with NoGenerationChunks after llmError for an empty provider stream" $ do
    eventsRef <- newIORef []
    let model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream = Just (\_ -> pure [])
            }
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
    streamChatModel model (ModelText "hello") defaultCallOptions
      { callConfig = config
      }
      `shouldThrow` (== NoGenerationChunks)
    events <- reverse <$> readIORef eventsRef
    case [response | EvLlmError _ _ response <- events] of
      [Just response] ->
        llmResponseGenerations response `shouldBe` []
      _ -> expectationFailure "expected one llmError for the empty stream"

  it "falls back to invoke when the streaming switch is disabled" $ do
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "stream")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
          )
            { chatModelStream = Just (\_ -> pure [streamed])
            , chatModelDisableStreaming = StreamingDisabled
            }
    chunks <- streamChatModel model (ModelText "hello") defaultCallOptions
    chunks `shouldBe` [AIChunk (aiMessageChunk (TextContent "invoke"))]

  it "The three settings of the streaming switch: gives invoke at never, stream at always, and stream then invoke at skip-only-with-tools" $ do
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "stream")))
            Nothing
        model switch =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
          )
            { chatModelStream = Just (\_ -> pure [streamed])
            , chatModelDisableStreaming = switch
            }
        withTool =
          defaultCallOptions
            { callTools = [DefinitionFunction "bound-tool" Nothing []]
            }
    neverChunks <-
      streamChatModel (model StreamingDisabled) (ModelText "hello") defaultCallOptions
    map messageChunkContent neverChunks
      `shouldBe` [TextContent "invoke"]
    alwaysChunks <-
      streamChatModel (model StreamingAllowed) (ModelText "hello") defaultCallOptions
    map messageChunkContent alwaysChunks
      `shouldBe` [TextContent "stream", TextContent ""]
    noToolChunks <-
      streamChatModel
        (model StreamingDisabledWithTools)
        (ModelText "hello")
        defaultCallOptions
    map messageChunkContent noToolChunks
      `shouldBe` [TextContent "stream", TextContent ""]
    toolChunks <-
      streamChatModel
        (model StreamingDisabledWithTools)
        (ModelText "hello")
        withTool
    map messageChunkContent toolChunks
      `shouldBe` [TextContent "invoke"]

  it "treats tools bound with bindTools like call tools in the streaming switch" $ do
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "stream")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
          )
            { chatModelStream = Just (\_ -> pure [streamed])
            , chatModelDisableStreaming = StreamingDisabledWithTools
            , chatModelSupportsTools = True
            }
    case bindTools model [DefinitionFunction "bound-tool" Nothing []] ChoiceAny of
      Left failure -> expectationFailure ("unexpected binding failure: " <> show failure)
      Right bound -> do
        chunks <- streamChatModel bound (ModelText "hello") defaultCallOptions
        map messageChunkContent chunks `shouldBe` [TextContent "invoke"]

  it "passes the call tools to the stream operation" $ do
    toolsRef <- newIORef []
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "stream")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
          )
            { chatModelStream =
                Just $ \request -> do
                  modifyIORef' toolsRef (const (generateTools request))
                  pure [streamed]
            }
        tool = DefinitionFunction "call-tool" (Just "a tool") []
    _ <-
      streamChatModel
        model
        (ModelText "hello")
        defaultCallOptions {callTools = [tool]}
    readIORef toolsRef `shouldReturn` [tool]

  it "serves an invocation by generate unless the call asks for streaming" $ do
    let streamed =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (TextContent "stream")))
            Nothing
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "invoke"))))
          )
            { chatModelStream = Just (\_ -> pure [streamed])
            , chatModelDisableStreaming = StreamingAllowed
            }
    message <- invokeChatModel model (ModelText "hello") defaultCallOptions
    message `shouldBe` MessageAI (aiMessage (TextContent "invoke"))

  it "fails with StreamChunkNotAssistant for a non-assistant generation" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageHuman (humanMessage (TextContent "invoke"))))
    streamChatModel model (ModelText "hello") defaultCallOptions
      `shouldThrow` (== StreamChunkNotAssistant)

  it "One invocation reports one start and one end: sees one start with batch size one, one end with one candidate, and no error" $ do
    eventsRef <- newIORef []
    let config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            , rcRunId = Just (RunId "run-1")
            }
        options = defaultCallOptions {callConfig = config}
        message = MessageAI (aiMessage (TextContent "hello"))
        model = simpleChatModel "test" (\_ -> pure message)
    result <-
      generateChatModel model [[MessageHuman (humanMessage (TextContent "hi"))]] options
    events <- reverse <$> readIORef eventsRef
    let starts =
          [ (batchSize, invocation, optionsMap)
          | EvChatModelStart _ _ _ _ invocation optionsMap batchSize <- events
          ]
        ends = [response | EvLlmEnd _ response <- events]
        failures = [failure | EvLlmError _ failure _ <- events]
    length starts `shouldBe` 1
    map (\(batchSize, _, _) -> batchSize) starts `shouldBe` [1]
    map (\(_, invocation, _) -> Map.lookup "stop" invocation) starts
      `shouldBe` [Just (toJSON ([] :: [Text]))]
    map (\(_, _, optionsMap) -> Map.lookup "stop" optionsMap) starts
      `shouldBe` [Just (toJSON ([] :: [Text]))]
    length ends `shouldBe` 1
    map llmResponseGenerations ends `shouldBe` [[[message]]]
    length failures `shouldBe` 0
    llmResultGenerations result
      `shouldBe` [[ChatGenerationValue (chatGeneration message Nothing)]]

  it "reports llmEnd with one candidate, the provider output and the raw result JSON" $ do
    eventsRef <- newIORef []
    let providerOutput = object ["model_name" .= ("test" :: Text)]
        message = MessageAI (aiMessage (TextContent "hello"))
        model =
          defaultChatModel "test" $ \_ ->
            pure
              ChatResult
                { chatResultGenerations = [chatGeneration message Nothing]
                , chatResultOutput = Just providerOutput
                }
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
        options = defaultCallOptions {callConfig = config}
    _ <-
      generateChatModel
        model
        [[MessageHuman (humanMessage (TextContent "hi"))]]
        options
    events <- reverse <$> readIORef eventsRef
    case [response | EvLlmEnd _ response <- events] of
      [response] -> do
        llmResponseGenerations response `shouldBe` [[message]]
        llmResponseLlmOutput response `shouldBe` Just providerOutput
        llmResponseRaw response `shouldSatisfy` hasRawResultKeys
      _ -> expectationFailure "expected exactly one end event"

  it "passes the partial response to llmError when a later prompt fails" $ do
    eventsRef <- newIORef []
    callsRef <- newIORef (0 :: Int)
    let model =
          simpleChatModel "test" $ \_ -> do
            call <-
              atomicModifyIORef' callsRef (\current -> (current + 1, current))
            if call == 0
              then pure (MessageAI (aiMessage (TextContent "first")))
              else ioError (userError "provider failure")
        config =
          defaultRunnableConfig
            { rcCallbacks = HandlerList [recordingHandler eventsRef]
            }
        options = defaultCallOptions {callConfig = config}
    generateChatModel
      model
      [ [MessageHuman (humanMessage (TextContent "one"))]
      , [MessageHuman (humanMessage (TextContent "two"))]
      ]
      options
      `shouldThrow` \failure ->
        "provider failure"
          `Text.isInfixOf` Text.pack (displayException (failure :: SomeException))
    events <- reverse <$> readIORef eventsRef
    case [response | EvLlmError _ _ response <- events] of
      [Just response] -> do
        map (map messageContent) (llmResponseGenerations response)
          `shouldBe` [[TextContent "first"]]
        llmResponseRaw response `shouldSatisfy` hasRawResultKeys
      _ -> expectationFailure "expected one llmError with the partial response"

  it "carries the run id, parent id, tags and metadata of the configuration on the run" $ do
    eventsRef <- newIORef []
    let manager =
          emptyManager
            { managerParentRunId = Just (RunId "parent-1")
            , managerLog = \_ -> pure ()
            }
        config =
          defaultRunnableConfig
            { rcCallbacks =
                ManagerCallbacks
                  (addHandler False (recordingHandler eventsRef) manager)
            , rcRunId = Just (RunId "run-1")
            , rcTags = ["config-tag"]
            , rcMetadata = Map.fromList [("config-key", toJSON True)]
            }
        options = defaultCallOptions {callConfig = config}
        defaultBase = chatModelBase (defaultChatModel "test" emptyGeneration)
        base =
          (simpleChatModel "test" (\_ -> pure (MessageAI (aiMessage (TextContent "hello")))))
            { chatModelBase =
                defaultBase
                  { baseTags = ["model-tag"]
                  , baseMetadata = Map.fromList [("model-key", toJSON False)]
                  }
            }
    _ <- generateChatModel base [[MessageHuman (humanMessage (TextContent "hi"))]] options
    events <- reverse <$> readIORef eventsRef
    case [meta | EvChatModelStart meta _ _ _ _ _ _ <- events] of
      [meta] -> do
        eventRunId meta `shouldBe` RunId "run-1"
        eventParentRunId meta `shouldBe` Just (RunId "parent-1")
        eventTags meta `shouldBe` ["config-tag", "model-tag"]
        Map.lookup "config-key" (eventMetadata meta)
          `shouldBe` Just (toJSON True)
        Map.lookup "model-key" (eventMetadata meta)
          `shouldBe` Just (toJSON False)
      _ -> expectationFailure "expected exactly one chat model start"

  it "turns an image data block into the OpenAI image form and a file data block into data plus base64" $ do
    let imageBlock =
          object
            [ "type" .= ("image" :: Text)
            , "source_type" .= ("base64" :: Text)
            , "mime_type" .= ("image/png" :: Text)
            , "data" .= ("aGk=" :: Text)
            ]
        fileBlock =
          object
            [ "type" .= ("file" :: Text)
            , "mime_type" .= ("application/pdf" :: Text)
            , "base64" .= ("JVBERi0=" :: Text)
            ]
        singleKeyBlock = object ["text" .= ("hello" :: Text)]
        message =
          MessageHuman            (humanMessage (blocks [imageBlock, fileBlock, singleKeyBlock]))
        expectedImage =
          object
            [ "type" .= ("image_url" :: Text)
            , "image_url"
                .= object
                  ["url" .= ("data:image/png;base64,aGk=" :: Text)]
            ]
        expectedFile =
          object
            [ "type" .= ("file" :: Text)
            , "mime_type" .= ("application/pdf" :: Text)
            , "data" .= ("JVBERi0=" :: Text)
            , "source_type" .= ("base64" :: Text)
            ]
        expectedSingleKey =
          object
            [ "type" .= ("text" :: Text)
            , "text" .= ("hello" :: Text)
            ]
    case formatForTracing [message] of
      [MessageHuman formatted] ->
        messageContent (MessageHuman formatted)
          `shouldBe` blocks
            [expectedImage, expectedFile, expectedSingleKey]
      _ -> expectationFailure "expected one human message"

  it "gives a single-key block without type its type key and leaves a file_id image unchanged" $ do
    let singleKeyBlock = object ["foo" .= ("bar" :: Text)]
        fileIdImage =
          object
            [ "type" .= ("image" :: Text)
            , "file_id" .= ("file-1" :: Text)
            ]
        message =
          MessageHuman (humanMessage (blocks [singleKeyBlock, fileIdImage]))
    case formatForTracing [message] of
      [MessageHuman formatted] ->
        messageContent (MessageHuman formatted)
          `shouldBe` blocks
            [ object
                [ "type" .= ("foo" :: Text)
                , "foo" .= ("bar" :: Text)
                ]
            , fileIdImage
            ]
      _ -> expectationFailure "expected one human message"

  it "reads LC_OUTPUT_VERSION v1 on a fresh model" $
    withEnvironment "LC_OUTPUT_VERSION" (Just "v1") $ do
      model <- newChatModel (defaultChatModel "test" emptyGeneration)
      chatModelOutputVersion model `shouldBe` Just ContentStandardVersion
      outputVersionOf model `shouldBe` ContentStandardVersion

  it "defaults to the provider version when LC_OUTPUT_VERSION is unset" $
    withEnvironment "LC_OUTPUT_VERSION" Nothing $ do
      model <- newChatModel (defaultChatModel "test" emptyGeneration)
      chatModelOutputVersion model `shouldBe` Just ContentProviderVersion
      outputVersionOf model `shouldBe` ContentProviderVersion

  it "keeps an explicit output version over the environment" $
    withEnvironment "LC_OUTPUT_VERSION" (Just "v1") $ do
      model <-
        newChatModel
          ( (defaultChatModel "test" emptyGeneration)
              { chatModelOutputVersion = Just ContentProviderVersion
              }
          )
      chatModelOutputVersion model `shouldBe` Just ContentProviderVersion

  it "The standard version rewrites the content of a message: rewrites content to one text block with output_version v1 and keeps hello by default" $ do
    let message = MessageAI (aiMessage (TextContent "hello"))
        standardModel =
          (simpleChatModel "test" (\_ -> pure message))
            { chatModelOutputVersion = Just ContentStandardVersion
            }
        providerModel =
          (simpleChatModel "test" (\_ -> pure message))
            { chatModelOutputVersion = Just ContentProviderVersion
            }
        expectedBlock =
          object ["type" .= ("text" :: Text), "text" .= ("hello" :: Text)]
    standardMessage <-
      invokeChatModel standardModel (ModelText "hello") defaultCallOptions
    messageContent standardMessage `shouldBe` blocks [expectedBlock]
    Map.lookup
      "output_version"
      (messageResponseMetadata (messageBase standardMessage))
      `shouldBe` Just (toJSON ("v1" :: Text))
    providerMessage <-
      invokeChatModel providerModel (ModelText "hello") defaultCallOptions
    messageContent providerMessage `shouldBe` TextContent "hello"

  it "The environment variable sets the default version: reads LC_OUTPUT_VERSION v1 on a fresh model and returns the standard content" $
    withEnvironment "LC_OUTPUT_VERSION" (Just "v1") $ do
      model <-
        newChatModel
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "hello"))))
          )
      message <- invokeChatModel model (ModelText "hello") defaultCallOptions
      messageContent message
        `shouldBe` blocks
          [object ["type" .= ("text" :: Text), "text" .= ("hello" :: Text)]]
      Map.lookup
        "output_version"
        (messageResponseMetadata (messageBase message))
        `shouldBe` Just (toJSON ("v1" :: Text))

  it "increases the block index only when the block type changes and leaves an existing index alone" $ do
    let providerChunk chunkBlocks =
          ChatGenerationChunk
            (AIChunk (aiMessageChunk (blocks chunkBlocks)))
            Nothing
        textBlockOf :: Text -> Value
        textBlockOf text =
          object ["type" .= ("text" :: Text), "text" .= text]
        indexedText :: Text -> Int -> Value
        indexedText text index =
          object
            [ "type" .= ("text" :: Text)
            , "text" .= text
            , "index" .= (index :: Int)
            ]
        model =
          ( simpleChatModel
              "test"
              (\_ -> pure (MessageAI (aiMessage (TextContent "fallback"))))
          )
            { chatModelStream =
                Just
                  ( \_ ->
                      pure
                        [ providerChunk [textBlockOf "a", textBlockOf "b"]
                        , providerChunk
                            [ object ["type" .= ("reasoning" :: Text), "reasoning" .= ("r" :: Text)]
                            , textBlockOf "c"
                            , textBlockOf "d"
                            ]
                        , providerChunk [indexedText "e" 7]
                        ]
                  )
            , chatModelOutputVersion = Just ContentStandardVersion
            }
    chunks <- streamChatModel model (ModelText "hello") defaultCallOptions
    map messageChunkContent (take 3 chunks)
      `shouldBe` [ blocks [indexedText "a" 0, indexedText "b" 0]
                 , blocks
                     [ object
                         [ "type" .= ("reasoning" :: Text)
                         , "reasoning" .= ("r" :: Text)
                         , "index" .= (1 :: Int)
                         ]
                     , indexedText "c" 2
                     , indexedText "d" 2
                     ]
                 , blocks [indexedText "e" 7]
                 ]

  it "A local cache is used and the global cache is left empty: returns hello, hello, goodbye and leaves the global cache empty and the local cache with two entries" $ do
    global <- newInMemoryCache Nothing
    local <- newInMemoryCache Nothing
    responsesRef <- newIORef (["hello", "goodbye"] :: [Text])
    let model =
          ( simpleChatModel "test" $ \_ -> do
              response <-
                atomicModifyIORef' responsesRef $ \case
                  (next : rest) -> (rest, next)
                  [] -> (["hello"], "hello")
              pure (MessageAI (aiMessage (TextContent response)))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            }
        prompt = ModelText "How are you?"
        otherPrompt = ModelText "meow?"
        promptKey = cachePromptKey (modelInputMessages prompt)
        otherKey = cachePromptKey (modelInputMessages otherPrompt)
        modelKey = cacheModelKey model defaultCallOptions
    withGlobalCache (Just global) $ do
      first <- invokeChatModel model prompt defaultCallOptions
      second <- invokeChatModel model prompt defaultCallOptions
      cachedFirst <- cacheLookup local promptKey modelKey
      cachedFirst `shouldSatisfy` isJust
      cacheLookup local otherKey modelKey `shouldReturn` Nothing
      third <- invokeChatModel model otherPrompt defaultCallOptions
      map messageContent [first, second, third]
        `shouldBe` [ TextContent "hello"
                   , TextContent "hello"
                   , TextContent "goodbye"
                   ]
      cacheLookup local promptKey modelKey
        `shouldReturn` Just
          [ ChatGenerationValue
              (chatGeneration (MessageAI (aiMessage (TextContent "hello"))) Nothing)
          ]
      cacheLookup local otherKey modelKey
        `shouldReturn` Just
          [ ChatGenerationValue
              (chatGeneration (MessageAI (aiMessage (TextContent "goodbye"))) Nothing)
          ]
      cacheLookup global promptKey modelKey `shouldReturn` Nothing
      cacheLookup global otherKey modelKey `shouldReturn` Nothing

  it "A disabled cache calls the model every time: returns hello then goodbye with no global entry when the cache is disabled" $ do
    global <- newInMemoryCache Nothing
    responsesRef <- newIORef (["hello", "goodbye"] :: [Text])
    let model =
          ( simpleChatModel "test" $ \_ -> do
              response <-
                atomicModifyIORef' responsesRef $ \case
                  (next : rest) -> (rest, next)
                  [] -> (["hello"], "hello")
              pure (MessageAI (aiMessage (TextContent response)))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheDisabled
                  }
            }
        prompt = ModelText "How are you?"
        promptKey = cachePromptKey (modelInputMessages prompt)
        modelKey = cacheModelKey model defaultCallOptions
    withGlobalCache (Just global) $ do
      first <- invokeChatModel model prompt defaultCallOptions
      second <- invokeChatModel model prompt defaultCallOptions
      map messageContent [first, second]
        `shouldBe` [TextContent "hello", TextContent "goodbye"]
      cacheLookup global promptKey modelKey `shouldReturn` Nothing

  it "A cache hit zeroes the total token cost: sets total_cost to 0 on the second response" $ do
    local <- newInMemoryCache Nothing
    let usage =
          object
            [ "input_tokens" .= (5 :: Int)
            , "output_tokens" .= (10 :: Int)
            , "total_tokens" .= (15 :: Int)
            ]
        message =
          MessageAI            ( (aiMessage (TextContent "hello"))
                { aiMessageBase =
                    (aiMessageBase (aiMessage (TextContent "hello")))
                      { messageResponseMetadata =
                          Map.singleton "usage_metadata" usage
                      }
                }
            )
        model =
          (simpleChatModel "test" (\_ -> pure message))
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            }
    first <- invokeChatModel model (ModelText "Hello") defaultCallOptions
    second <- invokeChatModel model (ModelText "Hello") defaultCallOptions
    usageOf first `shouldBe` Just usage
    usageOf second
      `shouldBe` Just
        ( object
            [ "input_tokens" .= (5 :: Int)
            , "output_tokens" .= (10 :: Int)
            , "total_tokens" .= (15 :: Int)
            , "total_cost" .= (0 :: Int)
            ]
        )

  it "A cache hit zeroes the typed usage total cost" $ do
    local <- newInMemoryCache Nothing
    let usage = UsageMetadata 5 10 15 Map.empty Map.empty (Just 0.25)
        message =
          MessageAI
            ( (aiMessage (TextContent "hello"))
                { aiUsageMetadata = Just usage
                }
            )
        model =
          (simpleChatModel "test" (\_ -> pure message))
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            }
    first <- invokeChatModel model (ModelText "Hello") defaultCallOptions
    second <- invokeChatModel model (ModelText "Hello") defaultCallOptions
    messageUsageMetadata first `shouldBe` Just usage
    fmap usageTotalCost (messageUsageMetadata second)
      `shouldBe` Just (Just 0)

  it "Bound tools are part of the cache key" $ do
    local <- newInMemoryCache Nothing
    responsesRef <- newIORef (0 :: Int)
    let model =
          ( simpleChatModel "test" $ \_ -> do
              index <-
                atomicModifyIORef' responsesRef (\current -> (current + 1, current))
              pure (MessageAI (aiMessage (TextContent (Text.pack (show index)))))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            , chatModelSupportsTools = True
            }
    case
        ( bindTools model [DefinitionFunction "first" Nothing []] ChoiceAny
        , bindTools model [DefinitionFunction "second" Nothing []] ChoiceAny
        )
      of
        (Right firstModel, Right secondModel) -> do
          first <- invokeChatModel firstModel (ModelText "hello") defaultCallOptions
          second <- invokeChatModel secondModel (ModelText "hello") defaultCallOptions
          messageContent first `shouldBe` TextContent "0"
          messageContent second `shouldBe` TextContent "1"
          readIORef responsesRef `shouldReturn` 2
        _ -> expectationFailure "expected both tool bindings to succeed"

  it "Message identifiers do not change the cache key: returns the same first response for unique-id-1, unique-id-2 and no id and leaves one entry" $ do
    local <- newInMemoryCache Nothing
    updatesRef <- newIORef (0 :: Int)
    responsesRef <- newIORef (["hello", "goodbye"] :: [Text])
    let countingCache =
          local
            { cacheUpdate = \promptKey configurationKey generations -> do
                modifyIORef' updatesRef (+ 1)
                cacheUpdate local promptKey configurationKey generations
            }
        model =
          ( simpleChatModel "test" $ \_ -> do
              response <-
                atomicModifyIORef' responsesRef $ \case
                  (next : rest) -> (rest, next)
                  [] -> (["hello"], "hello")
              pure (MessageAI (aiMessage (TextContent response)))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom countingCache
                  }
            }
        message = humanMessage (TextContent "How are you?")
        prompt = MessageHuman message
        identified identifier =
          MessageHuman            ( message
                { humanMessageBase =
                    (humanMessageBase message)
                      { messageId = Just identifier
                      }
                }
            )
        modelKey = cacheModelKey model defaultCallOptions
        expected =
          [ ChatGenerationValue
              (chatGeneration (MessageAI (aiMessage (TextContent "hello"))) Nothing)
          ]
    first <-
      invokeChatModel
        model
        (ModelMessages [identified "unique-id-1"])
        defaultCallOptions
    second <-
      invokeChatModel
        model
        (ModelMessages [identified "unique-id-2"])
        defaultCallOptions
    third <- invokeChatModel model (ModelMessages [prompt]) defaultCallOptions
    map messageContent [first, second, third]
      `shouldBe` replicate 3 (TextContent "hello")
    cachePromptKey [identified "unique-id-1"]
      `shouldBe` cachePromptKey [prompt]
    cachePromptKey [identified "unique-id-2"]
      `shouldBe` cachePromptKey [prompt]
    readIORef updatesRef `shouldReturn` 1
    cacheLookup local (cachePromptKey [prompt]) modelKey
      `shouldReturn` Just expected

  it "A cached plain generation becomes a chat generation: turns a cached plain generation hello into an assistant message" $ do
    local <- newInMemoryCache Nothing
    callsRef <- newIORef (0 :: Int)
    let model =
          ( simpleChatModel "test" $ \_ -> do
              modifyIORef' callsRef (+ 1)
              pure (MessageAI (aiMessage (TextContent "goodbye")))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            }
        prompt = ModelText "hello"
        promptKey = cachePromptKey (modelInputMessages prompt)
        modelKey = cacheModelKey model defaultCallOptions
    cacheUpdate
      local
      promptKey
      modelKey
      [PlainGeneration (Generation "hello" Nothing)]
    message <- invokeChatModel model prompt defaultCallOptions
    message `shouldBe` MessageAI (aiMessage (TextContent "hello"))
    readIORef callsRef `shouldReturn` 0

  it "fails with Asked to cache but no cache found for the global setting without a cache" $
    withGlobalCache Nothing $ do
      let model =
            ( simpleChatModel
                "test"
                (\_ -> pure (MessageAI (aiMessage (TextContent "hello"))))
            )
              { chatModelBase =
                  (chatModelBase (defaultChatModel "test" emptyGeneration))
                    { baseCache = CacheGlobal
                    }
              }
      invokeChatModel model (ModelText "hello") defaultCallOptions
        `shouldThrow` \failure ->
          "Asked to cache, but no cache found at `langchain.cache`."
            `Text.isInfixOf` Text.pack (displayException (failure :: SomeException))

  it "A cache hit consumes no token: waits for the first call and returns the two cache hits in under a twentieth of a second" $ do
    local <- newInMemoryCache Nothing
    limiter <-
      newInMemoryRateLimiter
        RateLimiterOptions
          { rateRequestsPerSecond = 10
          , rateCheckEveryNSeconds = 0.005
          , rateMaxBucketSize = 1
          }
    callsRef <- newIORef (0 :: Int)
    let model =
          ( simpleChatModel "test" $ \_ -> do
              modifyIORef' callsRef (+ 1)
              pure (MessageAI (aiMessage (TextContent "hello")))
          )
            { chatModelBase =
                (chatModelBase (defaultChatModel "test" emptyGeneration))
                  { baseCache = CacheCustom local
                  }
            , chatModelRateLimiter = Just limiter
            }
        prompt = ModelText "How are you?"
        promptKey = cachePromptKey (modelInputMessages prompt)
        modelKey = cacheModelKey model defaultCallOptions
    firstStart <- getMonotonicTime
    first <- invokeChatModel model prompt defaultCallOptions
    firstEnd <- getMonotonicTime
    first `shouldBe` MessageAI (aiMessage (TextContent "hello"))
    (firstEnd - firstStart) `shouldSatisfy` (>= 0.05)
    hitsStart <- getMonotonicTime
    second <- invokeChatModel model prompt defaultCallOptions
    third <- invokeChatModel model prompt defaultCallOptions
    hitsEnd <- getMonotonicTime
    map messageContent [second, third]
      `shouldBe` [TextContent "hello", TextContent "hello"]
    (hitsEnd - hitsStart) `shouldSatisfy` (< 0.05)
    readIORef callsRef `shouldReturn` 1
    cachedEntry <- cacheLookup local promptKey modelKey
    cachedEntry `shouldSatisfy` isJust

  it "emits one profile warning naming another then future_field" $ do
    let model =
          (defaultChatModel "test" emptyGeneration)
            { chatModelProfile = Just extraProfile
            }
        expected =
          case modelProfileWarning extraProfile of
            Just warning -> warning <> "\n"
            Nothing -> ""
    (_, warning) <- captureStderr (newChatModel model)
    length (Text.lines warning) `shouldBe` 1
    warning `shouldBe` expected
    warning
      `shouldSatisfy` Text.isInfixOf "['another', 'future_field']"
    warning
      `shouldSatisfy` Text.isInfixOf "Consider upgrading langchain-core"

  it "emits no warning for a profile with only declared keys" $ do
    let model =
          (defaultChatModel "test" emptyGeneration)
            { chatModelProfile = Just declaredProfile
            }
    (_, warning) <- captureStderr (newChatModel model)
    warning `shouldBe` ""

  it "refuses the JSON strategies unless the model lists them and supplies a structured call" $ do
    let model =
          (defaultChatModel "test" emptyGeneration)
            { chatModelSupportsTools = True
            }
    requireStructuredStrategy model StructuredJsonMode
      `shouldBe` Left (UnsupportedStructuredStrategy StructuredJsonMode)
    requireStructuredStrategy model StructuredJsonSchema
      `shouldBe` Left (UnsupportedStructuredStrategy StructuredJsonSchema)
    requireStructuredStrategy model StructuredToolCall
      `shouldBe` Right StructuredToolCall
    let listed =
          model
            { chatModelStructuredStrategies =
                [StructuredJsonMode, StructuredJsonSchema]
            }
    requireStructuredStrategy listed StructuredJsonMode
      `shouldBe` Left (UnsupportedStructuredStrategy StructuredJsonMode)
    requireStructuredStrategy listed StructuredJsonSchema
      `shouldBe` Left (UnsupportedStructuredStrategy StructuredJsonSchema)
    let supplied =
          listed
            { chatModelStructuredCall =
                Just (\_ _ -> pure (StructuredParsed Nothing))
            }
    requireStructuredStrategy supplied StructuredJsonMode
      `shouldBe` Right StructuredJsonMode
    requireStructuredStrategy supplied StructuredJsonSchema
      `shouldBe` Right StructuredJsonSchema

-- | The messages used by the unchanged-list example.
testMessages :: [Message]
testMessages =
  [ MessageHuman (humanMessage (TextContent "hello"))
  , MessageAI (aiMessage (TextContent "hi"))
  ]

-- | Cut a text at the first occurrence of any stop word.
cutAtFirstStop :: [Text] -> Text -> Text
cutAtFirstStop stops text =
  case
    [ prefix
    | stop <- stops
    , not (Text.null stop)
    , let (prefix, suffix) = Text.breakOn stop text
    , not (Text.null suffix)
    ] of
    [] -> text
    prefixes -> Text.take (minimum (map Text.length prefixes)) text

-- | The text of one candidate generation.
candidateContent :: GenerationValue -> Maybe Text
candidateContent (ChatGenerationValue generation) =
  case messageContent (chatGenerationMessage generation) of
    TextContent text -> Just text
    BlockContent _ -> Nothing
candidateContent (PlainGeneration _) = Nothing

-- | Whether a raw result value holds the generations and the provider output.
hasRawResultKeys :: Value -> Bool
hasRawResultKeys (Object raw) =
  KeyMap.member "generations" raw
    && KeyMap.member "llm_output" raw
hasRawResultKeys _ = False

-- | Build a block content from raw JSON blocks.
blocks :: [Value] -> Content
blocks = BlockContent . map contentBlockFromValue

-- | The usage metadata value carried by a message, when it has one.
usageOf :: Message -> Maybe Value
usageOf message =
  Map.lookup "usage_metadata" (messageResponseMetadata (messageBase message))

-- | The content of one message chunk.
messageChunkContent :: MessageChunk -> Content
messageChunkContent (AIChunk chunk) =
  messageContent (MessageAI (aiChunkMessage chunk))
messageChunkContent (HumanChunk chunk) =
  messageContent (MessageHuman (humanChunkMessage chunk))
messageChunkContent _ = TextContent ""

-- | The identifier of one message chunk.
messageChunkIdentifier :: MessageChunk -> Maybe Text
messageChunkIdentifier (AIChunk chunk) =
  messageId (aiMessageBase (aiChunkMessage chunk))
messageChunkIdentifier (HumanChunk chunk) =
  messageId (humanMessageBase (humanChunkMessage chunk))
messageChunkIdentifier _ = Nothing

-- | Give one message chunk a provider identifier.
withMessageIdentifier :: Text -> MessageChunk -> MessageChunk
withMessageIdentifier identifier (AIChunk chunk) =
  AIChunk
    chunk
      { aiChunkMessage =
          (aiChunkMessage chunk)
            { aiMessageBase =
                (aiMessageBase (aiChunkMessage chunk))
                  { messageId = Just identifier
                  }
            }
      }
withMessageIdentifier identifier (HumanChunk chunk) =
  HumanChunk
    chunk
      { humanChunkMessage =
          (humanChunkMessage chunk)
            { humanMessageBase =
                (humanMessageBase (humanChunkMessage chunk))
                  { messageId = Just identifier
                  }
            }
      }
withMessageIdentifier _ message = message

-- | A generation operation that produces no candidate.
emptyGeneration :: GenerateRequest -> IO ChatResult
emptyGeneration _ = pure (ChatResult [] Nothing)

-- | Whether an event is a new-token or an error event.
isTokenOrError :: CallbackEvent -> Bool
isTokenOrError EvLlmNewToken {} = True
isTokenOrError EvLlmError {} = True
isTokenOrError _ = False

-- | A handler that records every event it receives.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler eventsRef =
  CallbackHandler
    { handlerName = "recording"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event -> modifyIORef' eventsRef (event :)
    }

-- | A profile with only declared keys.
declaredProfile :: ModelProfile
declaredProfile =
  ModelProfile
    ( Map.fromList
        [ ("max_input_tokens", toJSON (100 :: Int))
        , ("tool_calling", toJSON True)
        ]
    )

-- | A profile with two undeclared keys.
extraProfile :: ModelProfile
extraProfile =
  ModelProfile
    ( Map.fromList
        [ ("max_input_tokens", toJSON (100 :: Int))
        , ("future_field", toJSON True)
        , ("another", toJSON True)
        ]
    )

-- | Run an action with an environment variable set or removed, restoring the
-- previous value afterwards.
withEnvironment :: String -> Maybe String -> IO a -> IO a
withEnvironment name value action = do
  previous <- lookupEnv name
  setOrUnset value
  action `finally` setOrUnset previous
  where
    setOrUnset Nothing = unsetEnv name
    setOrUnset (Just configured) = setEnv name configured

-- | Run an action with the given global cache, restoring the previous global
-- cache afterwards.
withGlobalCache :: Maybe Cache -> IO a -> IO a
withGlobalCache cache action = do
  previous <- getLlmCache
  setLlmCache cache
  action `finally` setLlmCache previous

-- | Run an action with standard error redirected to a temporary file, and
-- answer the action result together with the captured text.
captureStderr :: IO a -> IO (a, Text)
captureStderr action = do
  temporaryDirectory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporaryDirectory "chatmodels-warning"
  previous <- hDuplicate stderr
  hDuplicateTo handle stderr
  result <- action `finally` do
    hFlush stderr
    hDuplicateTo previous stderr
    hClose previous
    hClose handle
  bytes <- ByteString.readFile path
  removeFile path
  pure (result, TextEncoding.decodeUtf8 bytes)
