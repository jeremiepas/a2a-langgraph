module LangChain.Core.Tools.ConvertSpec (spec) where

import Control.Exception (evaluate, try)
import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks (defaultStartOptions)
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , ToolException (..)
  , ToolFailure (..)
  , ToolResult (..)
  , ToolRun (..)
  , runTool
  , toolArgs
  )
import LangChain.Core.Tools.Convert
  ( ToolBuildError (..)
  , ToolOptions (..)
  , defaultToolOptions
  , tool
  , toolWith
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | A callable that returns its argument unchanged.
identityRun :: Value -> IO Value
identityRun = pure

-- | An empty object schema carrying a description.
describedSchema :: Value
describedSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= object []
    , "description" .= ("schema description" :: Text)
    ]

-- | An object schema without a description.
plainSchema :: Value
plainSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= object []
    ]

-- | The explicit schema of the arg1/arg2/arg3 scenario.
explicitSchema :: Value
explicitSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "arg1" .= object ["type" .= ("integer" :: Text)]
          , "arg2" .= object ["type" .= ("boolean" :: Text)]
          , "arg3" .= object ["type" .= ("object" :: Text)]
          ]
    , "required" .= (["arg1", "arg2"] :: [Text])
    ]

-- | The tests of the tool builder.
spec :: Spec
spec = describe "LangChain.Core.Tools.Convert" $ do
  describe "description precedence" $ do
    it "keeps the explicit description over the schema description" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Just "explicit description"
              , optionSchema = Just (ArgsJson describedSchema)
              }
          base = toolWith options identityRun
      baseToolDescription base `shouldBe` "explicit description"

    it "uses the schema description when no explicit description is given" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Nothing
              , optionSchema = Just (ArgsJson describedSchema)
              }
          base = toolWith options identityRun
      baseToolDescription base `shouldBe` "schema description"

    it "uses a declared schema description when no explicit description is given" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Nothing
              , optionSchema =
                  Just
                    ( ArgsDeclared
                        (Just "Foo")
                        (Just "declared description")
                        []
                    )
              }
          base = toolWith options identityRun
      baseToolDescription base `shouldBe` "declared description"

    it "fails with a value error saying a description is required" $ do
      let options =
            (defaultToolOptions "no_description")
              { optionDescription = Nothing
              , optionInferSchema = False
              }
      outcome <-
        try (evaluate (toolWith options identityRun))
          :: IO (Either ToolBuildError BaseTool)
      case outcome of
        Left failure ->
          toolBuildErrorMessage failure
            `shouldSatisfy` Text.isInfixOf "description"
        Right _ ->
          expectationFailure
            "expected a build without a description to fail"

    it "fails when the schema has no description and none is given" $ do
      let options =
            (defaultToolOptions "no_description")
              { optionDescription = Nothing
              , optionSchema = Just (ArgsJson plainSchema)
              }
      outcome <-
        try (evaluate (toolWith options identityRun))
          :: IO (Either ToolBuildError BaseTool)
      case outcome of
        Left failure ->
          toolBuildErrorMessage failure
            `shouldSatisfy` Text.isInfixOf "description"
        Right _ ->
          expectationFailure
            "expected a schema without a description and no explicit one to fail"

  describe "toolWith construction" $ do
    it "builds a simple tool with the default tool_input schema when inference is disabled" $ do
      let options =
            (defaultToolOptions "dummy")
              { optionDescription = Just "test description"
              , optionInferSchema = False
              }
          base = toolWith options identityRun
      toolArgs base
        `shouldBe` object
          [ "tool_input"
              .= object ["type" .= ("string" :: Text)]
          ]

    it "builds a structured tool from declared arguments" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Just "Docstring thing."
              , optionArgs =
                  [ ArgSpec "bar" "integer" True Nothing Nothing
                  , ArgSpec "baz" "string" True Nothing Nothing
                  ]
              }
          base = toolWith options identityRun
      baseToolName base `shouldBe` "foo"
      baseToolDescription base `shouldBe` "Docstring thing."
      toolArgs base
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

    it "builds a simple tool that rejects several arguments when inference is disabled" $ do
      let options =
            (defaultToolOptions "structured_tool_input")
              { optionDescription = Just "Return the arguments directly."
              , optionArgs =
                  [ ArgSpec "arg1" "integer" True Nothing Nothing
                  , ArgSpec "arg2" "number" True Nothing Nothing
                  , ArgSpec "opt_arg" "object" False Nothing Nothing
                  ]
              , optionInferSchema = False
              }
          base = toolWith options identityRun
          arguments =
            object
              [ "arg1" .= (1 :: Int)
              , "arg2" .= (0.001 :: Double)
              , "opt_arg" .= object ["foo" .= ("bar" :: Text)]
              ]
          run =
            ToolRun
              { toolRunCallId = Nothing
              , toolRunInjectedArgs = mempty
              , toolRunManager = Nothing
              , toolRunStart = defaultStartOptions
              }
      outcome <-
        (try (runTool base arguments run) :: IO (Either ToolFailure ToolResult))
      case outcome of
        Left (ToolFailureException (ToolException (Just message))) -> do
          message `shouldSatisfy` Text.isInfixOf "Too many arguments"
          message `shouldSatisfy` Text.isInfixOf "structured_tool_input"
          message `shouldSatisfy` Text.isInfixOf "arg1"
        Left failure ->
          expectationFailure
            ("expected a tool exception, got " <> show failure)
        Right result ->
          expectationFailure
            ( "expected the simple tool to reject three arguments, got "
                <> show result
            )

    it "keeps the explicit arg1/arg2/arg3 schema and does not infer another" $ do
      let options =
            (defaultToolOptions "structured_tool")
              { optionDescription = Just "Docstring thing."
              , optionArgs =
                  [ ArgSpec "arg1" "integer" True Nothing Nothing
                  , ArgSpec "arg2" "boolean" True Nothing Nothing
                  , ArgSpec "arg3" "object" True Nothing Nothing
                  ]
              , optionSchema = Just (ArgsJson explicitSchema)
              }
          base = toolWith options identityRun
          explicitProperties =
            object
              [ "arg1" .= object ["type" .= ("integer" :: Text)]
              , "arg2" .= object ["type" .= ("boolean" :: Text)]
              , "arg3" .= object ["type" .= ("object" :: Text)]
              ]
      baseToolArgsSchema base `shouldBe` ArgsJson explicitSchema
      toolArgs base `shouldBe` explicitProperties

    it "keeps the explicit schema even when schema inference is disabled" $ do
      let options =
            (defaultToolOptions "structured_tool")
              { optionDescription = Just "Docstring thing."
              , optionArgs =
                  [ ArgSpec "inferred" "string" True Nothing Nothing
                  ]
              , optionSchema = Just (ArgsJson explicitSchema)
              , optionInferSchema = False
              }
          base = toolWith options identityRun
      baseToolArgsSchema base `shouldBe` ArgsJson explicitSchema

    it "returns the tool unchanged through tool" $ do
      let base =
            toolWith
              ((defaultToolOptions "foo") {optionDescription = Just "Foo."})
              identityRun
      baseToolName (tool base) `shouldBe` "foo"
      baseToolDescription (tool base) `shouldBe` "Foo."
