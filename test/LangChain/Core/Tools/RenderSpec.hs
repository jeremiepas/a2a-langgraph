module LangChain.Core.Tools.RenderSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import LangChain.Core.Tools.Base
  ( ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolResult (..)
  , ValidationErrorHandler (..)
  )
import LangChain.Core.Tools.Render
  ( ToolsRenderer
  , renderTextDescription
  , renderTextDescriptionAndArgs
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A tool built from an already-rendered JSON argument schema.
tool :: Text -> Text -> Value -> BaseTool
tool name description schema =
  BaseTool
    { baseToolName = name
    , baseToolDescription = description
    , baseToolArgsSchema = ArgsJson schema
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> pure (ToolResultValue arguments)
    }

-- | The @search@ tool of the rendering scenarios.
searchTool :: BaseTool
searchTool =
  tool
    "search"
    "This tool is used for search"
    ( object
        [ "properties"
            .= object
              [ "query"
                  .= object
                    [ "type" .= ("string" :: Text)
                    ]
              ]
        ]
    )

-- | The @calculator@ tool of the rendering scenarios.
calculatorTool :: BaseTool
calculatorTool =
  tool
    "calculator"
    "This tool is used for math"
    (object ["properties" .= object []])

-- | The tests of the tool renderers.
spec :: Spec
spec = describe "LangChain.Core.Tools.Render" $ do
  describe "renderTextDescription" $ do
    it "renders search and calculator one per line without arguments" $ do
      renderTextDescription [searchTool, calculatorTool]
        `shouldBe` "search - This tool is used for search\ncalculator - This tool is used for math"

    it "is the ToolsRenderer type" $ do
      let renderer :: ToolsRenderer
          renderer = renderTextDescription
      renderer [searchTool]
        `shouldBe` "search - This tool is used for search"

  describe "renderTextDescriptionAndArgs" $ do
    it "appends args: {\"query\": {\"type\": \"string\"}} to the search line" $ do
      renderTextDescriptionAndArgs [searchTool]
        `shouldBe` "search - This tool is used for search, args: {\"query\": {\"type\": \"string\"}}"

    it "renders one line per tool" $ do
      renderTextDescriptionAndArgs [searchTool, calculatorTool]
        `shouldBe` "search - This tool is used for search, args: {\"query\": {\"type\": \"string\"}}\ncalculator - This tool is used for math, args: {}"
