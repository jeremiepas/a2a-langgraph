module LangChain.Core.Tools.StructuredSpec (spec) where

import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolFailure (..)
  , ToolInput (..)
  , ToolResult (..)
  , ToolRun (..)
  , ValidationErrorHandler (..)
  , argsSchema
  , invokeTool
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

-- | The @add@ tool of the argument-validation scenarios.
addTool :: BaseTool
addTool =
  BaseTool
    { baseToolName = "add"
    , baseToolDescription = "Adds a and b."
    , baseToolArgsSchema =
        ArgsDeclared
          { argsDeclaredTitle = Just "add"
          , argsDeclaredDescription = Just "Adds a and b."
          , argsDeclaredArgs =
              [ describedArg "a" "integer" True "the first addend"
              , describedArg "b" "integer" True "the second addend"
              ]
          }
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> pure (addArguments arguments)
    }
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

-- | Whether a failure is an argument-validation failure.
isValidationFailure :: ToolFailure -> Bool
isValidationFailure = \case
  ToolFailureValidation _ -> True
  _ -> False

-- | The tests of a structured tool.
spec :: Spec
spec = describe "LangChain.Core.Tools.Structured" $ do
  describe "invokeTool argument validation" $ do
    let run =
          ToolRun
            { toolRunCallId = Nothing
            , toolRunInjectedArgs = mempty
            }

    it "returns 3 for the add tool with {\"a\": 1, \"b\": 2}" $ do
      result <-
        invokeTool
          addTool
          (ToolInputArgs (object ["a" .= (1 :: Int), "b" .= (2 :: Int)]))
          run
      result `shouldBe` ToolResultValue (toJSON (3 :: Int))

    it "raises a validation error when an argument has the wrong type" $ do
      invokeTool
        addTool
        (ToolInputArgs (object ["a" .= ("one" :: Text), "b" .= (2 :: Int)]))
        run
        `shouldThrow` isValidationFailure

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
