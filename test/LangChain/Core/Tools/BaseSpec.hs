module LangChain.Core.Tools.BaseSpec (spec) where

import Control.Exception (Exception, throwIO)
import Data.Aeson
  ( Value (..)
  , eitherDecodeStrict'
  , object
  , toJSON
  , (.=)
  )
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef
  ( IORef
  , modifyIORef'
  , newIORef
  , readIORef
  , writeIORef
  )
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.Callbacks
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , emptyManager
  , defaultStartOptions
  , defaultHandlerIgnore
  )
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , InjectedArg (..)
  , MessageStatus (..)
  , ResponseFormat (..)
  , ToolCall (..)
  , ToolErrorHandler (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolInput (..)
  , ToolMessage (..)
  , ToolResult (..)
  , ToolRun (..)
  , ValidationErrorHandler (..)
  , argsSchema
  , invokeTool
  , normalizeContent
  , runTool
  , toolArgs
  , toolCallSchema
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldThrow
  )

-- | The error a tool raises when its input parsing is not implemented.
newtype NotImplementedError = NotImplementedError ()
  deriving stock (Eq, Show)

instance Exception NotImplementedError

-- | An argument declaration without a description.
arg :: Text -> Text -> Bool -> ArgSpec
arg name jsonType required =
  ArgSpec
    { argSpecName = name
    , argSpecType = jsonType
    , argSpecRequired = required
    , argSpecDescription = Nothing
    , argSpecInjected = Nothing
    }

-- | An argument declaration with a description.
describedArg :: Text -> Text -> Bool -> Text -> ArgSpec
describedArg name jsonType required description =
  (arg name jsonType required)
    { argSpecDescription = Just description
    }

-- | An injected argument declaration.
injectedArg :: Text -> Text -> InjectedArg -> ArgSpec
injectedArg name jsonType injected =
  (arg name jsonType True)
    { argSpecInjected = Just injected
    }

-- | The tool exception behind a failure, when the failure carries one.
failureException :: ToolFailure -> Maybe ToolException
failureException = \case
  ToolFailureException exception -> Just exception
  ToolFailureValidation _ -> Nothing
  ToolFailureValue _ -> Nothing

-- | The tool of the structured scenarios, in either response format.
structuredTool :: ResponseFormat -> BaseTool
structuredTool format =
  BaseTool
    { baseToolName = "foo"
    , baseToolDescription = "Docstring thing."
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs = [arg "bar" "integer" True, arg "baz" "string" True]
          }
    , baseToolReturnDirect = False
    , baseToolResponseFormat = format
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> pure (ToolResultValue arguments)
    }

-- | The @foo@ tool of the injected tool-call identifier scenarios.
--
-- The tool declares @x@ and the injected @tool_call_id@ and runs the given
-- call, so each scenario can observe what the call received.
injectedTool :: (ToolRun -> Value -> IO Value) -> BaseTool
injectedTool run =
  (structuredTool Content)
    { baseToolName = "foo"
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs =
              [ arg "x" "integer" True
              , injectedArg "tool_call_id" "string" InjectedToolCallId
              ]
          }
    , baseToolRun = \context received ->
        ToolResultValue <$> run context received
    }

-- | The @foo@ tool of the generic injected-argument scenario.
--
-- The tool declares @x@ and the injected @state@ argument the caller supplies
-- through 'ToolRun'. Its call records the @state@ value it received, so a test
-- can observe that a model-supplied value never wins.
callerArgTool :: IORef (Maybe Value) -> BaseTool
callerArgTool record =
  (structuredTool Content)
    { baseToolName = "foo"
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs =
              [ arg "x" "integer" True
              , injectedArg "state" "object" InjectedToolArg
              ]
          }
    , baseToolRun = \_ received -> do
        let state =
              case received of
                Object fields -> KeyMap.lookup "state" fields
                _ -> Nothing
        writeIORef record state
        pure (ToolResultValue (fromMaybe Null state))
    }

-- | The @x@ argument of the arguments a run received.
runValueX :: Value -> Maybe Value
runValueX (Object fields) = KeyMap.lookup "x" fields
runValueX _ = Nothing

-- | The injected @tool_call_id@ of the arguments a run received.
runInjectedCallId :: Value -> Maybe Text
runInjectedCallId (Object fields) =
  case KeyMap.lookup "tool_call_id" fields of
    Just (String callId) -> Just callId
    _ -> Nothing
runInjectedCallId _ = Nothing

-- | The content-and-artifact tool of the split scenario.
--
-- Its call returns the fixed content @1 True@ paired with the arguments it
-- received, so the artifact of the resulting message is the argument object.
artifactTool :: BaseTool
artifactTool =
  (structuredTool ContentAndArtifact)
    { baseToolName = "structured_api"
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs =
              [ arg "arg1" "integer" True
              , arg "arg2" "boolean" True
              , arg "arg3" "object" True
              ]
          }
    , baseToolRun = \_ arguments ->
        pure (ToolResultValue (toJSON (String "1 True", arguments)))
    }

-- | The @structured_api@ tool of the Python tool-message test.
--
-- Its call produces the text the Python @_MockStructuredTool@ returns for the
-- arguments of the test, so the success message content is
-- @1 True {'img': 'base64string...'}@.
structuredApiTool :: BaseTool
structuredApiTool =
  (structuredTool Content)
    { baseToolName = "structured_api"
    , baseToolDescription = "A Structured Tool"
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs =
              [ arg "arg1" "integer" True
              , arg "arg2" "boolean" True
              , arg "arg3" "object" True
              ]
          }
    , baseToolRun = \_ _ ->
        pure (ToolResultValue (String "1 True {'img': 'base64string...'}"))
    }

-- | A tool whose call raises the given exception.
--
-- Its argument schema is an empty JSON object, so no declared argument stands
-- between the run and the call that raises. The handler is the tool error
-- policy the run applies.
exceptionTool :: ToolErrorHandler -> IO Value -> BaseTool
exceptionTool handler action =
  BaseTool
    { baseToolName = "exception"
    , baseToolDescription = "an exception-throwing tool"
    , baseToolArgsSchema = ArgsJson (object ["type" .= ("object" :: Text)])
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = handler
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ _ -> ToolResultValue <$> action
    }

-- | Whether a failure is the non-pair value failure of the response format.
--
-- The message must name the expected two-tuple and the type that was returned.
isPairFailure :: ToolFailure -> Bool
isPairFailure = \case
  ToolFailureValue message ->
    "two-tuple" `Text.isInfixOf` message
      && "string" `Text.isInfixOf` message
  _ -> False

-- | Whether a failure is the value error of a run that needed a full tool call.
isFullToolCallFailure :: ToolFailure -> Bool
isFullToolCallFailure = \case
  ToolFailureValue message ->
    "full tool call" `Text.isInfixOf` message
      && "tool_call_id" `Text.isInfixOf` message
  _ -> False

-- | The tests of the tool contract.
spec :: Spec
spec = describe "LangChain.Core.Tools.Base" $ do
  describe "BaseTool" $ do
    it "constructs one tool of each response format" $ do
      baseToolResponseFormat (structuredTool Content)
        `shouldBe` Content
      baseToolResponseFormat (structuredTool ContentAndArtifact)
        `shouldBe` ContentAndArtifact

    it "keeps the name, description and declared arguments" $ do
      let tool = structuredTool Content
      baseToolName tool `shouldBe` "foo"
      baseToolDescription tool `shouldBe` "Docstring thing."
      toolArgs tool
        `shouldBe` object
          [ "bar"
              .= object
                [ "title" .= ("Bar" :: Text)
                , "type" .= ("integer" :: Text)
                ]
          , "baz"
              .= object
                [ "title" .= ("Baz" :: Text)
                , "type" .= ("string" :: Text)
                ]
          ]

    it "requires both declared arguments in the tool-call schema" $ do
      toolCallSchema (structuredTool Content)
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "bar"
                    .= object
                      [ "title" .= ("Bar" :: Text)
                      , "type" .= ("integer" :: Text)
                      ]
                , "baz"
                    .= object
                      [ "title" .= ("Baz" :: Text)
                      , "type" .= ("string" :: Text)
                      ]
                ]
          , "required" .= (["bar", "baz"] :: [Text])
          , "description" .= ("Docstring thing." :: Text)
          ]

  describe "invokeTool" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        arguments =
          object
            [ "bar" .= (1 :: Int)
            , "baz" .= ("value" :: Text)
            ]

    it "runs a tool from its argument object without building a message" $ do
      result <- invokeTool (structuredTool Content) (ToolInputArgs arguments) run
      result `shouldBe` ToolResultValue arguments

    it "reads the identifier and arguments of a full tool call" $ do
      let call =
            ToolCall
              { toolCallId = Just "123"
              , toolCallName = "foo"
              , toolCallArgs = arguments
              }
      result <- invokeTool (structuredTool Content) (ToolInputCall call) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "123"
            , toolMessageName = "foo"
            , toolMessageContent = normalizeContent arguments
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

    it "returns a ToolMessage with content 1 True {'img': 'base64string...'}, id 123 and name structured_api" $ do
      let call =
            ToolCall
              { toolCallId = Just "123"
              , toolCallName = "structured_api"
              , toolCallArgs =
                  object
                    [ "arg1" .= (1 :: Int)
                    , "arg2" .= True
                    , "arg3" .= object ["img" .= ("base64string..." :: Text)]
                    ]
              }
      result <- invokeTool structuredApiTool (ToolInputCall call) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "123"
            , toolMessageName = "structured_api"
            , toolMessageContent = String "1 True {'img': 'base64string...'}"
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

    it "runs a text input as the tool argument" $ do
      result <- invokeTool (structuredTool Content) (ToolInputText "hello") run
      result `shouldBe` ToolResultValue (String "hello")

  describe "injected tool-call identifier" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        arguments = object ["x" .= (0 :: Int)]
        call =
          ToolCall
            { toolCallId = Just "bar"
            , toolCallName = "foo"
            , toolCallArgs = arguments
            }

    it "passes bar as tool_call_id and returns content 0 in a ToolMessage of id bar" $ do
      let foo =
            injectedTool $ \context received ->
              case (runInjectedCallId received, runValueX received) of
                (Just callId, Just value)
                  | callId == "bar"
                  , toolRunCallId context == Just "bar" ->
                      pure value
                _ ->
                  throwIO
                    ( ToolException
                        (Just "the injected tool_call_id was not bar")
                    )
      result <- invokeTool foo (ToolInputCall call) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "bar"
            , toolMessageName = "foo"
            , toolMessageContent = String "0"
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

    it "raises a value error saying a full tool call is required for {\"x\": 0}" $ do
      let foo = injectedTool (\_ _ -> pure Null)
      invokeTool foo (ToolInputArgs arguments) run
        `shouldThrow` isFullToolCallFailure

    it "passes real_tool_call_id instead of the fake_llm_id in the arguments" $ do
      let foo =
            injectedTool $ \_ received ->
              case runInjectedCallId received of
                Just callId -> pure (String callId)
                Nothing ->
                  throwIO
                    (ToolException (Just "missing injected tool_call_id"))
          overriding =
            call
              { toolCallId = Just "real_tool_call_id"
              , toolCallArgs =
                  object
                    [ "x" .= (0 :: Int)
                    , "tool_call_id" .= ("fake_llm_id" :: Text)
                    ]
              }
      result <- invokeTool foo (ToolInputCall overriding) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "real_tool_call_id"
            , toolMessageName = "foo"
            , toolMessageContent = String "real_tool_call_id"
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

  describe "injected caller argument" $ do
    let context injected =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = injected
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        modelArguments =
          object
            [ "x" .= (0 :: Int)
            , "state" .= object ["from" .= ("model" :: Text)]
            ]

    it "takes the other injected argument from ToolRun and never from the model arguments" $ do
      record <- newIORef Nothing
      let supplied = object ["from" .= ("caller" :: Text)]
          run = context (Map.fromList [("state", supplied)])
      result <-
        invokeTool
          (callerArgTool record)
          (ToolInputArgs modelArguments)
          run
      recorded <- readIORef record
      recorded `shouldBe` Just supplied
      result `shouldBe` ToolResultValue supplied

    it "drops a model-supplied value when the caller supplies no injected argument" $ do
      record <- newIORef Nothing
      result <-
        invokeTool
          (callerArgTool record)
          (ToolInputArgs modelArguments)
          (context mempty)
      recorded <- readIORef record
      recorded `shouldBe` Nothing
      result `shouldBe` ToolResultValue Null

    it "fails with a value error when an InjectedToolCallId tool is invoked without a full call" $ do
      let foo = injectedTool (\_ _ -> pure Null)
          run = context mempty
          arguments = object ["x" .= (0 :: Int)]
      invokeTool foo (ToolInputArgs arguments) run
        `shouldThrow` isFullToolCallFailure
      invokeTool foo (ToolInputText "0") run
        `shouldThrow` isFullToolCallFailure

  describe "response formats" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        arguments =
          object
            [ "arg1" .= (1 :: Int)
            , "arg2" .= True
            , "arg3" .= object ["img" .= ("base64string..." :: Text)]
            ]
        call =
          ToolCall
            { toolCallId = Just "123"
            , toolCallName = "structured_api"
            , toolCallArgs = arguments
            }

    it "splits the pair into content 1 True and the argument artifact for call 123" $ do
      result <- invokeTool artifactTool (ToolInputCall call) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "123"
            , toolMessageName = "structured_api"
            , toolMessageContent = String "1 True"
            , toolMessageArtifact = Just arguments
            , toolMessageStatus = MessageSuccess
            }

    it "raises a value error naming the two-tuple and the returned type for the text 1 True" $ do
      invokeTool
        artifactTool
          { baseToolRun = \_ _ -> pure (ToolResultValue (String "1 True"))
          }
        (ToolInputCall call)
        run
        `shouldThrow` isPairFailure

  describe "content normalization" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        call =
          ToolCall
            { toolCallId = Just "call_abc123"
            , toolCallName = "foo"
            , toolCallArgs =
                object
                  [ "bar" .= (1 :: Int)
                  , "baz" .= ("value" :: Text)
                  ]
            }
        toolReturning value =
          (structuredTool Content)
            { baseToolRun = \_ _ -> pure (ToolResultValue value)
            }

    it "keeps the text block of call_abc123 unchanged" $ do
      let blocks =
            toJSON
              [ object
                  [ "type" .= ("text" :: Text)
                  , "foo" .= ("bar" :: Text)
                  ]
              ]
      result <- invokeTool (toolReturning blocks) (ToolInputCall call) run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "call_abc123"
            , toolMessageName = "foo"
            , toolMessageContent = blocks
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

    it "turns the bad block into the text [{\"type\": \"bad\", \"foo\": \"bar\"}]" $ do
      let block =
            object
              [ "type" .= ("bad" :: Text)
              , "foo" .= ("bar" :: Text)
              ]
      result <- invokeTool (toolReturning (toJSON [block])) (ToolInputCall call) run
      case result of
        ToolResultMessage message ->
          case toolMessageContent message of
            String text ->
              eitherDecodeStrict' (encodeUtf8 text)
                `shouldBe` Right (toJSON [block])
            content ->
              expectationFailure ("expected JSON text content, got " <> show content)
        ToolResultValue content ->
          expectationFailure ("expected a tool message, got " <> show content)
        ToolResultMessages _ ->
          expectationFailure "expected a single tool message, got a message list"

  describe "tool-output results" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        call =
          ToolCall
            { toolCallId = Just "call_abc123"
            , toolCallName = "foo"
            , toolCallArgs =
                object
                  [ "bar" .= (1 :: Int)
                  , "baz" .= ("value" :: Text)
                  ]
            }
        outputMessage callId content =
          ToolMessage
            { toolMessageCallId = callId
            , toolMessageName = "foo"
            , toolMessageContent = content
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }
        toolReturning result =
          (structuredTool Content) {baseToolRun = \_ _ -> pure result}

    it "returns the text of a tool as content" $ do
      result <-
        invokeTool
          (toolReturning (ToolResultValue (String "plain text")))
          (ToolInputCall call)
          run
      result
        `shouldBe` ToolResultMessage
          (outputMessage "call_abc123" (String "plain text"))

    it "returns a ToolMessage result unchanged without building another message" $ do
      let message = outputMessage "inner_call" (String "already a message")
      result <-
        invokeTool
          (toolReturning (ToolResultMessage message))
          (ToolInputCall call)
          run
      result `shouldBe` ToolResultMessage message

    it "returns a non-empty list of ToolMessage values unchanged" $ do
      let messages =
            [ outputMessage "sub-1" (String "a")
            , outputMessage "sub-2" (String "b")
            ]
      result <-
        invokeTool
          (toolReturning (ToolResultMessages messages))
          (ToolInputCall call)
          run
      result `shouldBe` ToolResultMessages messages

    it "turns an empty list of tool messages into content" $ do
      result <-
        invokeTool
          (toolReturning (ToolResultMessages []))
          (ToolInputCall call)
          run
      result
        `shouldBe` ToolResultMessage
          (outputMessage "call_abc123" (toJSON ([] :: [Value])))

  describe "callbacks" $ do
    let arguments =
          object
            [ "bar" .= (1 :: Int)
            , "baz" .= ("value" :: Text)
            ]
        recordingHandler recording =
          CallbackHandler
            { handlerName = "recording"
            , handlerIgnore = defaultHandlerIgnore
            , handlerRaiseError = False
            , handlerOn = \event -> modifyIORef' recording (event :)
            }
        countWhen predicate = length . filter predicate
        isStart = \case
          EvToolStart {} -> True
          _ -> False
        isEnd = \case
          EvToolEnd {} -> True
          _ -> False
        isError = \case
          EvToolError {} -> True
          _ -> False
        managedRun recording =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager =
                Just (emptyManager {managerHandlers = [recordingHandler recording]})
            , toolRunStart = defaultStartOptions
            }

    it "sees one start and one end per run" $ do
      recording <- newIORef []
      let run = managedRun recording
      first <- invokeTool (structuredTool Content) (ToolInputArgs arguments) run
      first `shouldBe` ToolResultValue arguments
      second <- invokeTool (structuredTool Content) (ToolInputArgs arguments) run
      second `shouldBe` ToolResultValue arguments
      events <- reverse <$> readIORef recording
      countWhen isStart events `shouldBe` 2
      countWhen isEnd events `shouldBe` 2
      countWhen isError events `shouldBe` 0

    it "reports an error instead of an end when the run aborts" $ do
      recording <- newIORef []
      let run = managedRun recording
          raised = ToolException (Just "boom")
          raising =
            (structuredTool Content)
              { baseToolRun = \_ _ -> throwIO raised
              }
      runTool raising arguments run
        `shouldThrow` (== ToolFailureException raised)
      events <- reverse <$> readIORef recording
      countWhen isStart events `shouldBe` 1
      countWhen isEnd events `shouldBe` 0
      countWhen isError events `shouldBe` 1

  describe "tool error policy" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        arguments = object ["x" .= (1 :: Int)]
        raised = ToolException (Just "boom")
        raising = throwIO raised
        handledBlocks =
          toJSON
            [ object
                [ "type" .= ("text" :: Text)
                , "text" .= ("handled error" :: Text)
                ]
            ]
        call =
          ToolCall
            { toolCallId = Just "call_1"
            , toolCallName = "exception"
            , toolCallArgs = object []
            }

    it "re-raises the tool exception when the setting is off" $ do
      runTool (exceptionTool ToolErrorRaise raising) arguments run
        `shouldThrow` (== ToolFailureException raised)

    it "uses the exception message for the message setting" $ do
      result <- runTool (exceptionTool ToolErrorMessage raising) arguments run
      result `shouldBe` ToolResultValue (String "boom")

    it "returns Tool execution error for a tool exception with no message" $ do
      result <-
        runTool
          (exceptionTool ToolErrorMessage (throwIO (ToolException Nothing)))
          arguments
          run
      result `shouldBe` ToolResultValue (String "Tool execution error")

    it "returns foo bar for the text setting" $ do
      result <- runTool (exceptionTool (ToolErrorText "foo bar") raising) arguments run
      result `shouldBe` ToolResultValue (String "foo bar")

    it "returns the handler's content-block list for a handled tool exception" $ do
      result <-
        runTool
          (exceptionTool (ToolErrorHandler (\_ -> pure handledBlocks)) raising)
          arguments
          run
      result `shouldBe` ToolResultValue handledBlocks

    it "returns an error ToolMessage with the handler block and call id call_1" $ do
      -- The content-block list the task names, decoded from its JSON form.
      let handled =
            eitherDecodeStrict'
              "[{\"type\": \"text\", \"text\": \"handled error\"}]"
      case handled of
        Left message ->
          expectationFailure ("invalid handled blocks: " <> message)
        Right blocks -> do
          result <-
            invokeTool
              (exceptionTool (ToolErrorHandler (\_ -> pure blocks)) raising)
              (ToolInputCall call)
              run
          result
            `shouldBe` ToolResultMessage
              ToolMessage
                { toolMessageCallId = "call_1"
                , toolMessageName = "exception"
                , toolMessageContent = blocks
                , toolMessageArtifact = Nothing
                , toolMessageStatus = MessageError
                }

    it "stringifies an invalid handler block sequence" $ do
      let invalid = toJSON [object ["text" .= ("foo" :: Text)]]
      result <-
        invokeTool
          (exceptionTool (ToolErrorHandler (\_ -> pure invalid)) raising)
          (ToolInputCall call)
          run
      result
        `shouldBe` ToolResultMessage
          ToolMessage
            { toolMessageCallId = "call_1"
            , toolMessageName = "exception"
            , toolMessageContent = String "[{\"text\": \"foo\"}]"
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageError
            }

    it "propagates the ValueError some error even when handling is on" $ do
      let failure = ToolFailureValue "some error"
          settings =
            [ ToolErrorRaise
            , ToolErrorMessage
            , ToolErrorText "foo bar"
            , ToolErrorHandler (\_ -> pure (String "handled"))
            ]
      mapM_
        ( \setting ->
            runTool
              (exceptionTool setting (throwIO failure))
              arguments
              run
              `shouldThrow` (== failure)
        )
        settings

  describe "validation error policy" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }
        arguments = object []
        withValidation handler =
          (structuredTool Content)
            { baseToolHandleValidationError = handler
            }

    it "re-raises the validation failure when the setting is off" $ do
      runTool (withValidation ValidationErrorRaise) arguments run
        `shouldThrow` (== ToolFailureValidation "missing required argument bar")

    it "returns Tool input validation error for arguments that do not fit the schema" $ do
      result <-
        runTool
          (withValidation ValidationErrorDefault)
          arguments
          run
      result `shouldBe` ToolResultValue (String "Tool input validation error")

    it "returns foo bar for the text setting and for the handler" $ do
      textResult <-
        runTool
          (withValidation (ValidationErrorText "foo bar"))
          arguments
          run
      textResult `shouldBe` ToolResultValue (String "foo bar")
      handlerResult <-
        runTool
          (withValidation (ValidationErrorHandler (\_ -> pure (String "foo bar"))))
          arguments
          run
      handlerResult `shouldBe` ToolResultValue (String "foo bar")

    it "propagates the NotImplementedError raised while parsing the input" $ do
      let failure = NotImplementedError ()
          validArguments =
            object
              [ "bar" .= (1 :: Int)
              , "baz" .= ("value" :: Text)
              ]
          settings =
            [ ValidationErrorRaise
            , ValidationErrorDefault
            , ValidationErrorText "foo bar"
            , ValidationErrorHandler (\_ -> pure (String "foo bar"))
            ]
          raisingTool setting =
            (structuredTool Content)
              { baseToolHandleValidationError = setting
              , baseToolRun = \_ _ -> throwIO failure
              }
      mapM_
        ( \setting ->
            runTool (raisingTool setting) validArguments run
              `shouldThrow` (== failure)
        )
        settings

  describe "declared schema" $ do
    it "renders the titles, descriptions and required names" $ do
      let tool =
            (structuredTool Content)
              { baseToolArgsSchema =
                  ArgsDeclared
                    { argsDeclaredTitle = Just "Foo"
                    , argsDeclaredDescription = Just "A foo tool."
                    , argsDeclaredArgs =
                        [ describedArg "bar" "integer" True "the bar value"
                        , describedArg "baz" "string" True "the baz value"
                        ]
                    }
              }
      toolCallSchema tool
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "bar"
                    .= object
                      [ "title" .= ("Bar" :: Text)
                      , "type" .= ("integer" :: Text)
                      , "description" .= ("the bar value" :: Text)
                      ]
                , "baz"
                    .= object
                      [ "title" .= ("Baz" :: Text)
                      , "type" .= ("string" :: Text)
                      , "description" .= ("the baz value" :: Text)
                      ]
                ]
          , "required" .= (["bar", "baz"] :: [Text])
          , "title" .= ("Foo" :: Text)
          , "description" .= ("A foo tool." :: Text)
          ]

    it "keeps only some_arg when run_manager and callbacks are declared" $ do
      let declaredArgs =
            [ arg "some_arg" "string" True
            , arg "run_manager" "object" True
            , arg "callbacks" "object" True
            ]
          tool =
            (structuredTool Content)
              { baseToolArgsSchema =
                  ArgsDeclared
                    { argsDeclaredTitle = Nothing
                    , argsDeclaredDescription = Nothing
                    , argsDeclaredArgs = declaredArgs
                    }
              }
          onlySomeArg =
            object
              [ "some_arg"
                  .= object
                    [ "title" .= ("Some Arg" :: Text)
                    , "type" .= ("string" :: Text)
                    ]
              ]
      toolArgs tool `shouldBe` onlySomeArg
      argsSchema Nothing (Just "Docstring thing.") declaredArgs
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties" .= onlySomeArg
          , "required" .= (["some_arg"] :: [Text])
          , "description" .= ("Docstring thing." :: Text)
          ]
      toolCallSchema tool
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties" .= onlySomeArg
          , "required" .= (["some_arg"] :: [Text])
          , "description" .= ("Docstring thing." :: Text)
          ]

    it "leaves tool_call_id out of the tool-call schema and keeps only x" $ do
      let tool =
            (structuredTool Content)
              { baseToolArgsSchema =
                  ArgsDeclared
                    { argsDeclaredTitle = Nothing
                    , argsDeclaredDescription = Nothing
                    , argsDeclaredArgs =
                        [ arg "x" "integer" True
                        , injectedArg "tool_call_id" "string" InjectedToolCallId
                        ]
                    }
              }
      toolArgs tool
        `shouldBe` object
          [ "x"
              .= object
                [ "title" .= ("X" :: Text)
                , "type" .= ("integer" :: Text)
                ]
          , "tool_call_id"
              .= object
                [ "title" .= ("Tool Call Id" :: Text)
                , "type" .= ("string" :: Text)
                ]
          ]
      toolCallSchema tool
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "x"
                    .= object
                      [ "title" .= ("X" :: Text)
                      , "type" .= ("integer" :: Text)
                      ]
                ]
          , "required" .= (["x"] :: [Text])
          , "description" .= ("Docstring thing." :: Text)
          ]

    it "filters the generic injected argument marker too" $ do
      let tool =
            (structuredTool Content)
              { baseToolArgsSchema =
                  ArgsDeclared
                    { argsDeclaredTitle = Nothing
                    , argsDeclaredDescription = Nothing
                    , argsDeclaredArgs =
                        [ arg "x" "integer" True
                        , injectedArg "state" "object" InjectedToolArg
                        ]
                    }
              }
      toolArgs tool
        `shouldBe` object
          [ "x"
              .= object
                [ "title" .= ("X" :: Text)
                , "type" .= ("integer" :: Text)
                ]
          , "state"
              .= object
                [ "title" .= ("State" :: Text)
                , "type" .= ("object" :: Text)
                ]
          ]
      toolCallSchema tool
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "x"
                    .= object
                      [ "title" .= ("X" :: Text)
                      , "type" .= ("integer" :: Text)
                      ]
                ]
          , "required" .= (["x"] :: [Text])
          , "description" .= ("Docstring thing." :: Text)
          ]

  describe "ToolRun" $ do
    it "carries the call identifier, the injected values and the callback context" $ do
      let context =
            ToolRun
              { toolRunCallId = Just "call_1"
              , toolRunInjectedArgs = mempty
              , toolRunManager = Nothing
              , toolRunStart = defaultStartOptions
              }
      toolRunCallId context `shouldBe` Just "call_1"
      toolRunInjectedArgs context `shouldBe` mempty
      case toolRunManager context of
        Nothing -> pure ()
        Just _ -> expectationFailure "expected no callback manager"
      toolRunStart context `shouldBe` defaultStartOptions

  describe "ToolException and ToolFailure" $ do
    it "constructs a tool exception and reads its message" $ do
      toolExceptionMessage (ToolException (Just "boom")) `shouldBe` Just "boom"
      toolExceptionMessage (ToolException Nothing) `shouldBe` Nothing

    it "wraps the tool exception in the matching failure constructor" $ do
      let exception = ToolException (Just "boom")
      failureException (ToolFailureException exception) `shouldBe` Just exception
      toolExceptionMessage exception `shouldBe` Just "boom"

    it "constructs the validation and value failures" $ do
      failureException (ToolFailureValidation "bad") `shouldBe` Nothing
      failureException (ToolFailureValue "bad") `shouldBe` Nothing
