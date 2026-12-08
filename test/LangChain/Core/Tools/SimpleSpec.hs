module LangChain.Core.Tools.SimpleSpec (spec) where

import Control.Exception (try)
import Data.Aeson (object, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolResult
  , ToolRun (..)
  , ValidationErrorHandler (..)
  , runTool
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldSatisfy)

-- | The simple tool of the single-input scenarios.
--
-- It is built without a caller schema and carries the single default
-- @tool_input@ argument that every simple tool exposes.
simpleTool :: BaseTool
simpleTool =
  BaseTool
    { baseToolName = "structured_tool_input"
    , baseToolDescription = "Return the arguments directly."
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Nothing
          , argsDeclaredDescription = Nothing
          , argsDeclaredArgs =
              [ ArgSpec
                  { argSpecName = "tool_input"
                  , argSpecType = "string"
                  , argSpecRequired = True
                  , argSpecDescription = Nothing
                  , argSpecInjected = Nothing
                  }
              ]
          }
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> pure arguments
    }

-- | The run context of the simple-tool scenarios.
runContext :: ToolRun
runContext =
  ToolRun
    { toolRunCallId = Nothing
    , toolRunInjectedArgs = mempty
    }

-- | The tests of a simple tool.
spec :: Spec
spec = describe "LangChain.Core.Tools.Simple" $ do
  describe "runTool" $ do
    it "raises a ToolException naming structured_tool_input and its three arguments" $ do
      let arguments =
            object
              [ "arg1" .= (1 :: Int)
              , "arg2" .= (0.001 :: Double)
              , "opt_arg" .= object ["foo" .= ("bar" :: Text)]
              ]
      outcome <-
        ( try (runTool simpleTool arguments runContext)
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
