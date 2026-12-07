module LangChain.Core.LanguageModels.StructuredSpec (spec) where

import Control.Exception (fromException)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import LangChain.Core.LanguageModels.ChatModels
  ( ChatModel (..)
  , ChatModelError (..)
  , GenerateRequest (..)
  , ModelInput (..)
  , StructuredStrategy (..)
  , ToolChoice (..)
  , ToolDefinition (..)
  , defaultCallOptions
  , simpleChatModel
  )
import LangChain.Core.LanguageModels.Structured
  ( ModelRefusalError (..)
  , StructuredError (..)
  , StructuredOptions (..)
  , StructuredOutput (..)
  , defaultStructuredOptions
  , resolveSchemaName
  , withStructuredOutput
  )
import LangChain.Core.Messages
  ( AIMessage (..)
  , BaseMessage (..)
  , Content (..)
  , Message (..)
  , aiMessage
  )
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

-- | The tests of the structured-output wrapper.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Structured" $ do
  it "returns the argument object of a matching Answer tool call" $ do
    let message =
          AI
            ( aiMessage
                (BlockContent [toolCall "Answer" (object ["answer" .= ("yes" :: Text)])])
            )
    output <- callStructured (structuredModel message) defaultStructuredOptions
    case output of
      StructuredParsed (Just value) ->
        value `shouldBe` object ["answer" .= ("yes" :: Text)]
      _ -> expectationFailure "expected the parsed Answer argument object"

  it "returns Nothing when no tool call matches the schema name" $ do
    let message =
          AI
            ( aiMessage
                (BlockContent [toolCall "Other" (object [])])
            )
    output <- callStructured (structuredModel message) defaultStructuredOptions
    case output of
      StructuredParsed Nothing -> pure ()
      _ -> expectationFailure "expected no parsed value"

  it "returns the raw message with no parsed value and no error when no call matches" $ do
    let message = AI (aiMessage (TextContent "no call"))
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

  it "raises a model refusal error when the model refuses without the raw message" $ do
    callStructured (structuredModel refusalMessage) defaultStructuredOptions
      `shouldThrow` \failure ->
        case fromException failure :: Maybe ModelRefusalError of
          Just _ -> True
          Nothing -> False

  it "returns a model refusal error as the parsing failure with the raw message" $ do
    let message =
          AI
            ( aiMessage
                ( BlockContent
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

  it "fails with StructuredArgumentsNotJson when the matching arguments are not JSON" $ do
    let message =
          AI
            ( aiMessage
                (BlockContent [toolCall "Answer" (String "not-json")])
            )
    callStructured (structuredModel message) defaultStructuredOptions
      `shouldThrow` \failure ->
        case fromException failure :: Maybe StructuredError of
          Just (StructuredArgumentsNotJson _) -> True
          Nothing -> False

  it "returns invalid argument JSON as the parsing failure with the raw message" $ do
    let message =
          AI
            ( aiMessage
                (BlockContent [toolCall "Answer" (String "not-json")])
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
          AI
            assistant
              { aiMessageBase =
                  (aiMessageBase assistant)
                    { baseMessageAdditionalKwargs =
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
              pure (AI (aiMessage (TextContent "done")))
          )
            { chatModelSupportsTools = True
            }
    case withStructuredOutput model answerSchema defaultStructuredOptions of
      Left failure ->
        expectationFailure ("unexpected wrapper failure: " <> show failure)
      Right call -> do
        _ <- call (ModelText "hello") defaultCallOptions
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

  it "refuses a JSON strategy the model does not offer" $ do
    let message = AI (aiMessage (TextContent "done"))
        model = structuredModel message
        options =
          defaultStructuredOptions
            { structuredStrategy = StructuredJsonMode
            }
    case withStructuredOutput model answerSchema options of
      Left failure ->
        failure `shouldBe` UnsupportedStructuredStrategy StructuredJsonMode
      Right _ ->
        expectationFailure "expected the JSON mode strategy to be refused"

  it "refuses structured output on a model without tool support" $ do
    let model =
          simpleChatModel
            "test"
            (\_ -> pure (AI (aiMessage (TextContent "done"))))
    case withStructuredOutput model answerSchema defaultStructuredOptions of
      Left failure -> failure `shouldBe` StructuredOutputNotImplemented
      Right _ -> expectationFailure "expected structured output to be refused"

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

-- | Build the wrapper, fail on a refusal, and invoke it once.
callStructured :: ChatModel -> StructuredOptions -> IO StructuredOutput
callStructured model options =
  case withStructuredOutput model answerSchema options of
    Left failure ->
      fail ("unexpected structured-output wrapper failure: " <> show failure)
    Right call -> call (ModelText "hello") defaultCallOptions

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
  AI
    ( aiMessage
        ( BlockContent
            [ object
                [ "type" .= ("refusal" :: Text)
                , "category" .= ("safety" :: Text)
                , "text" .= ("I cannot help" :: Text)
                ]
            ]
        )
    )
