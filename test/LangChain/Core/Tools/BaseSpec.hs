module LangChain.Core.Tools.BaseSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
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
  , toolArgs
  , toolCallSchema
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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
    , baseToolRun = \_ arguments -> pure arguments
    }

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
            , toolMessageContent = arguments
            , toolMessageArtifact = Nothing
            , toolMessageStatus = MessageSuccess
            }

    it "runs a text input as the tool argument" $ do
      result <- invokeTool (structuredTool Content) (ToolInputText "hello") run
      result `shouldBe` ToolResultValue (String "hello")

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

  describe "ToolRun" $ do
    it "carries the call identifier and the injected argument values" $ do
      let context =
            ToolRun
              { toolRunCallId = Just "call_1"
              , toolRunInjectedArgs = mempty
              }
      toolRunCallId context `shouldBe` Just "call_1"
      toolRunInjectedArgs context `shouldBe` mempty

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
