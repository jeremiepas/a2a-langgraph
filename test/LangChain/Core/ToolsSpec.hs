-- | Import test for the tool umbrella.
--
-- Every name the umbrella exports is imported here from
-- 'LangChain.Core.Tools' alone, so a name that stops being re-exported breaks
-- this module at compile time. The assertions then keep each constructor and
-- field in use.
module LangChain.Core.ToolsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import LangChain.Core.Callbacks (defaultStartOptions)
import LangChain.Core.Tools
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , InjectedArg (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolRun (..)
  , ValidationErrorHandler (..)
  , toolArgs
  , toolCallSchema
  )
import LangChain.Core.Tools.Base (ToolResult (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | An argument declaration that exercises every 'ArgSpec' field.
arg :: ArgSpec
arg =
  ArgSpec
    { argSpecName = "x"
    , argSpecType = "integer"
    , argSpecRequired = True
    , argSpecDescription = Just "the x value"
    , argSpecInjected = Just InjectedToolArg
    }

-- | A tool that exercises every 'BaseTool' field.
tool :: BaseTool
tool =
  BaseTool
    { baseToolName = "foo"
    , baseToolDescription = "Docstring thing."
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Just "Foo"
          , argsDeclaredDescription = Just "A foo tool."
          , argsDeclaredArgs = [arg]
          }
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Just (object ["provider" .= ("test" :: String)])
    , baseToolHandleToolError = ToolErrorText "handled"
    , baseToolHandleValidationError = ValidationErrorText "invalid"
    , baseToolRun = \_ arguments -> pure (ToolResultValue arguments)
    }

-- | A label for each tool-error policy, so that every constructor is used.
toolErrorLabel :: ToolErrorHandler -> Text
toolErrorLabel = \case
  ToolErrorRaise -> "raise"
  ToolErrorMessage -> "message"
  ToolErrorText text -> text
  ToolErrorHandler _ -> "handler"

-- | A label for each validation-error policy, so that every constructor is used.
validationErrorLabel :: ValidationErrorHandler -> Text
validationErrorLabel = \case
  ValidationErrorRaise -> "raise"
  ValidationErrorDefault -> "default"
  ValidationErrorText text -> text
  ValidationErrorHandler _ -> "handler"

-- | A label for each tool failure, so that every constructor is used.
toolFailureLabel :: ToolFailure -> Text
toolFailureLabel = \case
  ToolFailureException _ -> "exception"
  ToolFailureValidation _ -> "validation"
  ToolFailureValue _ -> "value"

-- | The tests of the umbrella re-exports.
spec :: Spec
spec = describe "LangChain.Core.Tools" $ do
  describe "argument declarations" $ do
    it "re-exports ArgSpec, InjectedArg and ArgsSchema" $ do
      argSpecName arg `shouldBe` "x"
      argSpecType arg `shouldBe` "integer"
      argSpecRequired arg `shouldBe` True
      argSpecDescription arg `shouldBe` Just "the x value"
      argSpecInjected arg `shouldBe` Just InjectedToolArg
      argSpecInjected (arg {argSpecInjected = Just InjectedToolCallId})
        `shouldBe` Just InjectedToolCallId
      case baseToolArgsSchema tool of
        ArgsDeclared title description args -> do
          title `shouldBe` Just "Foo"
          description `shouldBe` Just "A foo tool."
          args `shouldBe` [arg]
        ArgsJson _ -> error "expected a declared schema"

    it "re-exports the two schema projections" $ do
      toolArgs tool
        `shouldBe` object
          [ "x"
              .= object
                [ "title" .= ("X" :: Text)
                , "type" .= ("integer" :: Text)
                , "description" .= ("the x value" :: Text)
                ]
          ]
      toolCallSchema tool
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties" .= object []
          , "title" .= ("Foo" :: Text)
          , "description" .= ("A foo tool." :: Text)
          ]
      let jsonSchema =
            object
              [ "properties"
                  .= object
                    [ "y"
                        .= object
                          [ "title" .= ("Y" :: Text)
                          , "type" .= ("string" :: Text)
                          ]
                    ]
              ]
      toolArgs (tool {baseToolArgsSchema = ArgsJson jsonSchema})
        `shouldBe` object
          [ "y"
              .= object
                [ "title" .= ("Y" :: Text)
                , "type" .= ("string" :: Text)
                ]
          ]

  describe "response formats" $ do
    it "re-exports Content and ContentAndArtifact" $ do
      baseToolResponseFormat tool `shouldBe` Content
      baseToolResponseFormat (tool {baseToolResponseFormat = ContentAndArtifact})
        `shouldBe` ContentAndArtifact

  describe "failures" $ do
    it "re-exports ToolException and every ToolFailure constructor" $ do
      toolExceptionMessage (ToolException (Just "boom")) `shouldBe` Just "boom"
      toolFailureLabel (ToolFailureException (ToolException Nothing))
        `shouldBe` "exception"
      toolFailureLabel (ToolFailureValidation "bad") `shouldBe` "validation"
      toolFailureLabel (ToolFailureValue "bad") `shouldBe` "value"

  describe "error policies" $ do
    it "re-exports every ToolErrorHandler constructor" $ do
      toolErrorLabel ToolErrorRaise `shouldBe` "raise"
      toolErrorLabel ToolErrorMessage `shouldBe` "message"
      toolErrorLabel (ToolErrorText "handled") `shouldBe` "handled"
      toolErrorLabel (ToolErrorHandler (\_ -> pure Null)) `shouldBe` "handler"

    it "re-exports every ValidationErrorHandler constructor" $ do
      validationErrorLabel ValidationErrorRaise `shouldBe` "raise"
      validationErrorLabel ValidationErrorDefault `shouldBe` "default"
      validationErrorLabel (ValidationErrorText "invalid") `shouldBe` "invalid"
      validationErrorLabel (ValidationErrorHandler (\_ -> pure Null))
        `shouldBe` "handler"

  describe "run context and tool record" $ do
    it "re-exports ToolRun and BaseTool" $ do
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
      baseToolName tool `shouldBe` "foo"
      baseToolDescription tool `shouldBe` "Docstring thing."
      baseToolReturnDirect tool `shouldBe` False
      baseToolExtras tool `shouldBe` Just (object ["provider" .= ("test" :: String)])
      toolErrorLabel (baseToolHandleToolError tool) `shouldBe` "handled"
      validationErrorLabel (baseToolHandleValidationError tool) `shouldBe` "invalid"
      result <- baseToolRun tool context (object ["x" .= (1 :: Int)])
      result `shouldBe` ToolResultValue (object ["x" .= (1 :: Int)])
