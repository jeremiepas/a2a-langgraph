module LangChain.Core.Tools.SimpleSpec (spec) where

import Control.Exception (evaluate, try)
import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks (defaultStartOptions)
import LangChain.Core.Tools.Base
  ( BaseTool (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolInput (..)
  , ToolResult (..)
  , ToolRun (..)
  , invokeTool
  , runTool
  , toolArgs
  )
import LangChain.Core.Tools.Convert
  ( ToolBuildError (..)
  , ToolOptions (..)
  , defaultToolOptions
  , toolWith
  )
import LangChain.Core.Tools.Simple
  ( SimpleTool (..)
  , simpleTool
  , simpleToolFromFunction
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | A callable that returns the single text argument it receives.
echo :: Text -> IO Value
echo text = pure (String text)

-- | The simple tool of the single-input scenarios.
--
-- It is built without a caller schema and carries the single default
-- @tool_input@ argument that every simple tool exposes.
simpleUnderTest :: BaseTool
simpleUnderTest =
  simpleBase
    (simpleTool "structured_tool_input" "Return the arguments directly." echo)

-- | The run context of the simple-tool scenarios.
runContext :: ToolRun
runContext =
  ToolRun
    { toolRunCallId = Nothing
    , toolRunInjectedArgs = mempty
    , toolRunManager = Nothing
    , toolRunStart = defaultStartOptions
    }

-- | The tests of a simple tool.
spec :: Spec
spec = describe "LangChain.Core.Tools.Simple" $ do
  describe "default argument schema" $ do
    it "defaults the argument schema to {\"tool_input\": {\"type\": \"string\"}}" $ do
      let expected =
            object
              [ "tool_input"
                  .= object ["type" .= ("string" :: Text)]
              ]
      toolArgs (simpleBase (simpleTool "echo" "Echo the input." echo))
        `shouldBe` expected
      toolArgs
        (simpleBase (simpleToolFromFunction "echo" (Just "Echo the input.") echo))
        `shouldBe` expected

    it "keeps the name and the explicit description" $ do
      let tool = simpleBase (simpleToolFromFunction "echo" (Just "Echo.") echo)
      baseToolName tool `shouldBe` "echo"
      baseToolDescription tool `shouldBe` "Echo."

  describe "description precedence" $ do
    it "keeps the explicit description when built through toolWith" $ do
      let base =
            toolWith
              ( (defaultToolOptions "echo")
                  { optionDescription = Just "Echo."
                  , optionInferSchema = False
                  }
              )
              (\value -> pure value)
      baseToolDescription base `shouldBe` "Echo."
      toolArgs base
        `shouldBe` object
          [ "tool_input"
              .= object ["type" .= ("string" :: Text)]
          ]

    it "fails with a value error when no description is given" $ do
      let options =
            (defaultToolOptions "echo")
              { optionDescription = Nothing
              , optionInferSchema = False
              }
      outcome <-
        try (evaluate (toolWith options (\value -> pure value)))
          :: IO (Either ToolBuildError BaseTool)
      case outcome of
        Left failure ->
          toolBuildErrorMessage failure
            `shouldSatisfy` Text.isInfixOf "description"
        Right _ ->
          expectationFailure
            "expected a simple build without a description to fail"

  describe "invokeTool" $ do
    it "runs the single argument of a one-argument text call" $ do
      result <-
        invokeTool
          (simpleBase (simpleToolFromFunction "echo" (Just "Echo.") echo))
          (ToolInputText "hello")
          runContext
      result `shouldBe` ToolResultValue (String "hello")

    it "runs the single argument of a one-argument object call" $ do
      result <-
        invokeTool
          (simpleBase (simpleToolFromFunction "echo" (Just "Echo.") echo))
          (ToolInputArgs (object ["tool_input" .= ("hello" :: Text)]))
          runContext
      result `shouldBe` ToolResultValue (String "hello")

  describe "runTool" $ do
    it "raises a ToolException naming structured_tool_input and its three arguments" $ do
      let arguments =
            object
              [ "arg1" .= (1 :: Int)
              , "arg2" .= (0.001 :: Double)
              , "opt_arg" .= object ["foo" .= ("bar" :: Text)]
              ]
      outcome <-
        ( try (runTool simpleUnderTest arguments runContext)
            :: IO (Either ToolFailure ToolResult)
        )
      case outcome of
        Left (ToolFailureException (ToolException (Just message))) -> do
          message `shouldSatisfy` Text.isInfixOf "structured_tool_input"
          message `shouldSatisfy` Text.isInfixOf "arg1"
          message `shouldSatisfy` Text.isInfixOf "arg2"
          message `shouldSatisfy` Text.isInfixOf "opt_arg"
        Left (ToolFailureException (ToolException Nothing)) ->
          expectationFailure "expected the tool exception to carry a message"
        Left failure ->
          expectationFailure ("expected a tool exception, got " <> show failure)
        Right result ->
          expectationFailure
            ("expected the simple tool to reject three arguments, got " <> show result)
