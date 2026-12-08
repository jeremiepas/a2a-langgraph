module LangChain.Core.LanguageModels.StructuredSpec (spec) where

import Control.Exception (SomeException, fromException)
import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import LangChain.Core.LanguageModels.ChatModels
  ( AIMessage (..)
  , ChatModel (..)
  , ChatModelError (..)
  , Content (..)
  , GenerateRequest (..)
  , Message (..)
  , ModelInput (..)
  , StructuredStrategy (..)
  , ToolChoice (..)
  , ToolDefinition (..)
  , aiMessage
  , chatModelRunnable
  , defaultRunnableConfig
  , humanMessage
  , invoke
  , simpleChatModel
  )
import LangChain.Core.Messages.Base (BaseMessage (messageAdditionalKwargs, messageResponseMetadata))
import LangChain.Core.Messages.Content (contentBlockFromValue)
import LangChain.Core.LanguageModels.Structured
  ( ModelRefusalError (..)
  , StructuredError (..)
  , StructuredOptions (..)
  , StructuredOutput (..)
  , defaultStructuredOptions
  , resolveSchemaName
  , withStructuredOutput
  )
import Test.Hspec
  ( Expectation
  , Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  , shouldThrow
  )

-- | Build a block content from raw JSON blocks.
blocks :: [Value] -> Content
blocks = BlockContent . map contentBlockFromValue

-- | The tests of the structured-output wrapper.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Structured" $ do
  it "A tool call is parsed into the schema value: returns the argument object of a matching Answer tool call" $ do
    let message =
          MessageAI            ( aiMessage
                (blocks [toolCall "Answer" (object ["answer" .= ("yes" :: Text)])])
            )
    output <- callStructured (structuredModel message) defaultStructuredOptions
    case output of
      StructuredParsed (Just value) ->
        value `shouldBe` object ["answer" .= ("yes" :: Text)]
      _ -> expectationFailure "expected the parsed Answer argument object"

  it "returns Nothing when no tool call matches the schema name" $ do
    let message =
          MessageAI            ( aiMessage
                (blocks [toolCall "Other" (object [])])
            )
    output <- callStructured (structuredModel message) defaultStructuredOptions
    case output of
      StructuredParsed Nothing -> pure ()
      _ -> expectationFailure "expected no parsed value"

  it "No tool call gives no parsed value: returns the raw message with no parsed value and no error when no call matches" $ do
    let message = MessageAI (aiMessage (TextContent "no call"))
    output <-
      callStructured
        (structuredModel message)
        defaultStructuredOptions {structuredIncludeRaw = True}
    case output of
      StructuredRaw raw parsed failure -> do
        raw `shouldBe` message
        parsed `shouldBe` Nothing
        failure `shouldSatisfy` isNothing
      _ -> expectationFailure "expected a raw structured result"

  it "A refusal fails the call or becomes the parsing failure: raises a model refusal error when the model refuses without the raw message" $ do
    callStructured (structuredModel refusalMessage) defaultStructuredOptions
      `shouldThrow` refusalWithMessage
        "Model refused to produce the requested output (category='safety'): I cannot help"

  it "A refusal fails the call or becomes the parsing failure: returns a model refusal error as the parsing failure with the raw message" $ do
    let message =
          MessageAI            ( aiMessage
                ( blocks
                    [ object
                        [ "type" .= ("refusal" :: Text)
                        , "category" .= ("safety" :: Text)
                        , "text" .= ("I cannot help" :: Text)
                        ]
                    , toolCall "Answer" (object ["answer" .= ("yes" :: Text)])
                    ]
                )
            )
    output <-
      callStructured
        (structuredModel message)
        defaultStructuredOptions {structuredIncludeRaw = True}
    case output of
      StructuredRaw raw parsed failure -> do
        raw `shouldBe` message
        parsed `shouldBe` Nothing
        case failure of
          Just exception ->
            case fromException exception :: Maybe ModelRefusalError of
              Just refusal -> refusalRawMessage refusal `shouldBe` Just message
              Nothing -> expectationFailure "expected a model refusal error"
          Nothing -> expectationFailure "expected a parsing failure"
      _ -> expectationFailure "expected a raw structured result"

  it "raises a model refusal error for a stop_reason refusal without the raw message" $ do
    callStructured (structuredModel stopRefusalMessage) defaultStructuredOptions
      `shouldThrow` refusalWithMessage
        "Model refused to produce the requested output (category='cyber'): cannot comply"

  it "returns a stop_reason refusal as the parsing failure with no parsed value with raw" $ do
    output <-
      callStructured
        (structuredModel stopRefusalMessage)
        defaultStructuredOptions {structuredIncludeRaw = True}
    case output of
      StructuredRaw raw parsed failure -> do
        raw `shouldBe` stopRefusalMessage
        parsed `shouldBe` Nothing
        case refusalErrorOf failure of
          Just refusal -> do
            refusalRawMessage refusal `shouldBe` Just stopRefusalMessage
            refusalErrorMessage refusal
              `shouldBe` "Model refused to produce the requested output (category='cyber'): cannot comply"
          Nothing -> expectationFailure "expected a model refusal error"
      _ -> expectationFailure "expected a raw structured result"

  it "checks a stop_reason refusal before a present tool call without the raw message" $ do
    callStructured (structuredModel stopRefusalWithToolCall) defaultStructuredOptions
      `shouldThrow` refusalWithMessage
        "Model refused to produce the requested output (category='cyber'): cannot comply"

  it "reports a stop_reason refusal before a present tool call with the raw message" $ do
    output <-
      callStructured
        (structuredModel stopRefusalWithToolCall)
        defaultStructuredOptions {structuredIncludeRaw = True}
    case output of
      StructuredRaw raw parsed failure -> do
        raw `shouldBe` stopRefusalWithToolCall
        parsed `shouldBe` Nothing
        case refusalErrorOf failure of
          Just refusal ->
            refusalRawMessage refusal `shouldBe` Just stopRefusalWithToolCall
          Nothing -> expectationFailure "expected a model refusal error"
      _ -> expectationFailure "expected a raw structured result"

  it "fails with StructuredArgumentsNotJson when the matching arguments are not JSON" $ do
    let message =
          MessageAI            ( aiMessage
                (blocks [toolCall "Answer" (String "not-json")])
            )
    callStructured (structuredModel message) defaultStructuredOptions
      `shouldThrow` \failure ->
        case fromException failure :: Maybe StructuredError of
          Just (StructuredArgumentsNotJson _) -> True
          Nothing -> False

  it "returns invalid argument JSON as the parsing failure with the raw message" $ do
    let message =
          MessageAI            ( aiMessage
                (blocks [toolCall "Answer" (String "not-json")])
            )
    output <-
      callStructured
        (structuredModel message)
        defaultStructuredOptions {structuredIncludeRaw = True}
    case output of
      StructuredRaw _ parsed failure -> do
        parsed `shouldBe` Nothing
        case failure of
          Just exception ->
            (fromException exception :: Maybe StructuredError)
              `shouldSatisfy` isJust
          Nothing -> expectationFailure "expected a parsing failure"
      _ -> expectationFailure "expected a raw structured result"

  it "parses an OpenAI tool call carried in additional data" $ do
    let assistant = aiMessage (TextContent "")
        message =
          MessageAI            assistant
              { aiMessageBase =
                  (aiMessageBase assistant)
                    { messageAdditionalKwargs =
                        Map.singleton
                          "tool_calls"
                          ( toJSON
                              [ object
                                  [ "function"
                                      .= object
                                        [ "name" .= ("Answer" :: Text)
                                        , "arguments"
                                            .= ("{\"answer\":\"yes\"}" :: Text)
                                        ]
                                  ]
                              ]
                          )
                    }
              }
    output <- callStructured (structuredModel message) defaultStructuredOptions
    case output of
      StructuredParsed (Just value) ->
        value `shouldBe` object ["answer" .= ("yes" :: Text)]
      _ -> expectationFailure "expected the parsed Answer argument object"

  it "binds the schema as one DefinitionSchema tool with ChoiceAny" $ do
    toolsRef <- newIORef []
    choiceRef <- newIORef Nothing
    let model =
          ( simpleChatModel "test" $ \request -> do
              modifyIORef' toolsRef (const (generateTools request))
              modifyIORef' choiceRef (const (generateToolChoice request))
              pure (MessageAI (aiMessage (TextContent "done")))
          )
            { chatModelSupportsTools = True
            }
    case withStructuredOutput model answerSchema defaultStructuredOptions of
      Left failure ->
        expectationFailure ("unexpected wrapper failure: " <> show failure)
      Right call -> do
        _ <- invoke call defaultRunnableConfig (ModelText "hello")
        readIORef toolsRef `shouldReturn` [DefinitionSchema answerSchema]
        readIORef choiceRef `shouldReturn` Just ChoiceAny

  it "resolves the schema name from the option, function name, title or name" $ do
    let functionSchema =
          object
            [ "function" .= object ["name" .= ("Answer" :: Text)]
            ]
        titleSchema = object ["title" .= ("Answer" :: Text)]
        nameSchema = object ["name" .= ("Answer" :: Text)]
        namedOptions =
          defaultStructuredOptions {structuredName = Just "Custom"}
    resolveSchemaName defaultStructuredOptions functionSchema
      `shouldBe` "Answer"
    resolveSchemaName defaultStructuredOptions titleSchema
      `shouldBe` "Answer"
    resolveSchemaName defaultStructuredOptions nameSchema
      `shouldBe` "Answer"
    resolveSchemaName namedOptions titleSchema
      `shouldBe` "Custom"

  it "refuses the JSON-mode and JSON-schema strategies unless the model lists them and supplies a structured call" $ do
    let model = structuredModel (MessageAI (aiMessage (TextContent "done")))
        jsonMode =
          defaultStructuredOptions
            { structuredStrategy = StructuredJsonMode
            }
        jsonSchema =
          defaultStructuredOptions
            { structuredStrategy = StructuredJsonSchema
            }
        listed =
          model
            { chatModelStructuredStrategies =
                [StructuredJsonMode, StructuredJsonSchema]
            }
        supplied =
          listed
            { chatModelStructuredCall =
                Just (\_ _ -> pure (StructuredParsed Nothing))
            }
    expectUnsupported StructuredJsonMode model jsonMode
    expectUnsupported StructuredJsonSchema model jsonSchema
    expectUnsupported StructuredJsonMode listed jsonMode
    expectUnsupported StructuredJsonSchema listed jsonSchema
    expectAccepted supplied jsonMode
    expectAccepted supplied jsonSchema

  it "refuses structured output on a model without tool support with the documented message" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (MessageAI (aiMessage (TextContent "done"))))
    case withStructuredOutput model answerSchema defaultStructuredOptions of
      Left failure -> do
        failure `shouldBe` StructuredOutputNotImplemented
        show failure
          `shouldBe` "with_structured_output is not implemented for this model."
      Right _ -> expectationFailure "expected structured output to be refused"

  it "invokes the structured runnable over ModelInput and returns the parsed value" $ do
    let message =
          MessageAI            ( aiMessage
                (blocks [toolCall "Answer" (object ["answer" .= ("yes" :: Text)])])
            )
    case withStructuredOutput (structuredModel message) answerSchema defaultStructuredOptions of
      Left failure ->
        expectationFailure ("unexpected wrapper failure: " <> show failure)
      Right runnable -> do
        output <- invoke runnable defaultRunnableConfig (ModelText "hello")
        case output of
          StructuredParsed (Just value) ->
            value `shouldBe` object ["answer" .= ("yes" :: Text)]
          _ -> expectationFailure "expected the parsed Answer argument object"

  it "invokes the chat model runnable over a ModelInput and returns the message" $ do
    let response = MessageAI (aiMessage (TextContent "hello"))
        model = simpleChatModel "test" (\_ -> pure response)
    message <-
      invoke (chatModelRunnable model) defaultRunnableConfig (ModelText "hello")
    message `shouldBe` response

  it "round trips a ModelInput through JSON" $ do
    let textInput = ModelText "hello"
        messageInput =
          ModelMessages
            [ MessageHuman (humanMessage (TextContent "hi"))
            , MessageAI (aiMessage (TextContent "hello"))
            ]
    (fromJSON (toJSON textInput) :: Result ModelInput) `shouldBe` Success textInput
    (fromJSON (toJSON messageInput) :: Result ModelInput)
      `shouldBe` Success messageInput

-- | The schema the wrapper binds and names.
answerSchema :: Value
answerSchema =
  object
    [ "title" .= ("Answer" :: Text)
    , "type" .= ("object" :: Text)
    ]

-- | A model that supports tools and returns the given message.
structuredModel :: Message -> ChatModel
structuredModel response =
  (simpleChatModel "test" (\_ -> pure response))
    { chatModelSupportsTools = True
    }

-- | Check that the wrapper refuses a strategy with its named failure.
expectUnsupported :: StructuredStrategy -> ChatModel -> StructuredOptions -> Expectation
expectUnsupported strategy model options =
  case withStructuredOutput model answerSchema options of
    Left failure ->
      failure `shouldBe` UnsupportedStructuredStrategy strategy
    Right _ ->
      expectationFailure ("expected " <> show strategy <> " to be refused")

-- | Check that the wrapper accepts a strategy the model offers.
expectAccepted :: ChatModel -> StructuredOptions -> Expectation
expectAccepted model options =
  case withStructuredOutput model answerSchema options of
    Left failure ->
      expectationFailure ("expected the strategy to be accepted, got " <> show failure)
    Right _ -> pure ()

-- | Build the wrapper, fail on a refusal, and invoke it once.
callStructured :: ChatModel -> StructuredOptions -> IO StructuredOutput
callStructured model options =
  case withStructuredOutput model answerSchema options of
    Left failure ->
      fail ("unexpected structured-output wrapper failure: " <> show failure)
    Right call -> invoke call defaultRunnableConfig (ModelText "hello")

-- | A standard tool-call content block.
toolCall :: Text -> Value -> Value
toolCall name arguments =
  object
    [ "type" .= ("tool_call" :: Text)
    , "name" .= name
    , "args" .= arguments
    ]

-- | An assistant message with one refusal block.
refusalMessage :: Message
refusalMessage =
  MessageAI    ( aiMessage
        ( blocks
            [ object
                [ "type" .= ("refusal" :: Text)
                , "category" .= ("safety" :: Text)
                , "text" .= ("I cannot help" :: Text)
                ]
            ]
        )
    )

-- | An assistant message that refuses through its stop reason.
stopRefusalMessage :: Message
stopRefusalMessage =
  withResponseMetadata
    (aiMessage (blocks []))
    (stopRefusalMetadata "cyber" "cannot comply")

-- | A refusing assistant message that also carries a tool call.
stopRefusalWithToolCall :: Message
stopRefusalWithToolCall =
  withResponseMetadata
    (aiMessage (blocks [toolCall "Answer" (object ["answer" .= ("yes" :: Text)])]))
    (stopRefusalMetadata "cyber" "cannot comply")

-- | Add response metadata to an assistant message.
withResponseMetadata :: AIMessage -> Map.Map Text Value -> Message
withResponseMetadata assistant metadata =
  MessageAI    assistant
      { aiMessageBase =
          (aiMessageBase assistant)
            { messageResponseMetadata = metadata
            }
      }

-- | The Anthropic refusal metadata of a stopped response.
stopRefusalMetadata :: Text -> Text -> Map.Map Text Value
stopRefusalMetadata category explanation =
  Map.fromList
    [ ("stop_reason", String "refusal")
    , ( "stop_details"
      , object
          [ "type" .= ("refusal" :: Text)
          , "category" .= category
          , "explanation" .= explanation
          ]
      )
    ]

-- | Match a raised refusal against its Python message.
refusalWithMessage :: Text -> SomeException -> Bool
refusalWithMessage expected failure =
  case fromException failure :: Maybe ModelRefusalError of
    Just refusal -> refusalErrorMessage refusal == expected
    Nothing -> False

-- | Read a refusal error out of a parsing failure.
refusalErrorOf :: Maybe SomeException -> Maybe ModelRefusalError
refusalErrorOf (Just failure) = fromException failure
refusalErrorOf Nothing = Nothing
