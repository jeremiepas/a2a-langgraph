module LangChain.Core.Tools.StructuredSpec (spec) where

import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Callbacks (defaultStartOptions)
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , ToolFailure (..)
  , ToolInput (..)
  , ToolResult (..)
  , ToolRun (..)
  , argsSchema
  , invokeTool
  , toolArgs
  , toolCallSchema
  )
import LangChain.Core.Tools.Convert
  ( ToolOptions (..)
  , defaultToolOptions
  , toolWith
  )
import LangChain.Core.Tools.Structured
  ( StructuredTool (..)
  , structuredTool
  , structuredToolFromFunction
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

-- | An argument declaration with a description.
describedArg :: Text -> Text -> Bool -> Text -> ArgSpec
describedArg name jsonType required description =
  ArgSpec
    { argSpecName = name
    , argSpecType = jsonType
    , argSpecRequired = required
    , argSpecDescription = Just description
    , argSpecInjected = Nothing
    }

-- | An argument declaration without a description.
requiredArg :: Text -> Text -> ArgSpec
requiredArg name jsonType =
  ArgSpec
    { argSpecName = name
    , argSpecType = jsonType
    , argSpecRequired = True
    , argSpecDescription = Nothing
    , argSpecInjected = Nothing
    }

-- | The @add@ tool of the argument-validation scenarios.
--
-- It is built through 'structuredTool' with an explicit two-argument schema,
-- so the scenarios exercise the constructor as well as the invocation.
addTool :: StructuredTool
addTool =
  structuredTool
    "add"
    (Just "Adds a and b.")
    [ describedArg "a" "integer" True "the first addend"
    , describedArg "b" "integer" True "the second addend"
    ]
    (\arguments -> pure (addArguments arguments))
  where
    addArguments (Object fields) =
      case (KeyMap.lookup "a" fields, KeyMap.lookup "b" fields) of
        (Just first, Just second) ->
          case (fromJSON first, fromJSON second) of
            (Success (left :: Int), Success (right :: Int)) ->
              toJSON (left + right)
            _ -> Null
        _ -> Null
    addArguments _ = Null

-- | A tool whose declared schema has one required and one optional argument.
searchTool :: StructuredTool
searchTool =
  structuredToolFromFunction
    "search"
    (Just "Searches with optional filters.")
    [ describedArg "query" "string" True "the query"
    , describedArg "limit" "integer" False "the maximum number of results"
    ]
    pure

-- | Whether a failure is an argument-validation failure.
isValidationFailure :: ToolFailure -> Bool
isValidationFailure = \case
  ToolFailureValidation _ -> True
  _ -> False

-- | The tests of a structured tool.
spec :: Spec
spec = describe "LangChain.Core.Tools.Structured" $ do
  describe "structuredTool construction" $ do
    it "builds foo with description Docstring thing. and required bar and baz" $ do
      let tool =
            structuredToolFromFunction
              "foo"
              (Just "Docstring thing.")
              [requiredArg "bar" "integer", requiredArg "baz" "string"]
              (\_ -> pure Null)
          base = structuredBase tool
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
      toolCallSchema base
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
          , "title" .= ("foo" :: Text)
          , "description" .= ("Docstring thing." :: Text)
          ]

    it "keeps an optional argument out of the required list" $ do
      let base = structuredBase searchTool
      toolArgs base
        `shouldBe` object
          [ "query"
              .= object
                [ "title" .= ("Query" :: Text)
                , "type" .= ("string" :: Text)
                , "description" .= ("the query" :: Text)
                ]
          , "limit"
              .= object
                [ "title" .= ("Limit" :: Text)
                , "type" .= ("integer" :: Text)
                , "description" .= ("the maximum number of results" :: Text)
                ]
          ]
      toolCallSchema base
        `shouldBe` object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "query"
                    .= object
                      [ "title" .= ("Query" :: Text)
                      , "type" .= ("string" :: Text)
                      , "description" .= ("the query" :: Text)
                      ]
                , "limit"
                    .= object
                      [ "title" .= ("Limit" :: Text)
                      , "type" .= ("integer" :: Text)
                      , "description" .= ("the maximum number of results" :: Text)
                      ]
                ]
          , "required" .= (["query"] :: [Text])
          , "title" .= ("search" :: Text)
          , "description" .= ("Searches with optional filters." :: Text)
          ]

    it "stores the callable in structuredFunc" $ do
      result <- structuredFunc searchTool (object ["query" .= ("haskell" :: Text)])
      result `shouldBe` object ["query" .= ("haskell" :: Text)]

  describe "invokeTool argument validation" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            , toolRunManager = Nothing
            , toolRunStart = defaultStartOptions
            }

    it "returns 3 for the add tool with {\"a\": 1, \"b\": 2}" $ do
      result <-
        invokeTool
          (structuredBase addTool)
          (ToolInputArgs (object ["a" .= (1 :: Int), "b" .= (2 :: Int)]))
          run
      result `shouldBe` ToolResultValue (toJSON (3 :: Int))

    it "runs the optional schema with the required argument alone" $ do
      let arguments = object ["query" .= ("haskell" :: Text)]
      result <- invokeTool (structuredBase searchTool) (ToolInputArgs arguments) run
      result `shouldBe` ToolResultValue arguments

    it "raises a validation error when an argument has the wrong type" $ do
      invokeTool
        (structuredBase addTool)
        (ToolInputArgs (object ["a" .= ("one" :: Text), "b" .= (2 :: Int)]))
        run
        `shouldThrow` isValidationFailure

  describe "description precedence" $ do
    let describedSchema =
          object
            [ "type" .= ("object" :: Text)
            , "properties" .= object []
            , "description" .= ("schema description" :: Text)
            ]

    it "keeps the explicit description over the schema description" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Just "explicit description"
              , optionSchema = Just (ArgsJson describedSchema)
              }
          base = toolWith options pure
      baseToolDescription base `shouldBe` "explicit description"

    it "uses the schema description when no explicit description is given" $ do
      let options =
            (defaultToolOptions "foo")
              { optionDescription = Nothing
              , optionSchema = Just (ArgsJson describedSchema)
              }
          base = toolWith options pure
      baseToolDescription base `shouldBe` "schema description"

    it "keeps the explicit arg1/arg2/arg3 schema and does not infer another" $ do
      let schema =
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
          options =
            (defaultToolOptions "structured_api")
              { optionDescription = Just "Docstring thing."
              , optionSchema = Just (ArgsJson schema)
              }
          base = toolWith options pure
      baseToolArgsSchema base `shouldBe` ArgsJson schema

  describe "argsSchema" $ do
    it "renders bar and baz with titles, the given descriptions and the required list" $ do
      argsSchema
        (Just "Foo")
        (Just "Docstring thing.")
        [ describedArg "bar" "integer" True "the bar value"
        , describedArg "baz" "string" True "the baz value"
        ]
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
          , "description" .= ("Docstring thing." :: Text)
          ]
