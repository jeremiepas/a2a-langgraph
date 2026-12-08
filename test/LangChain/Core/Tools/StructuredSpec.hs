module LangChain.Core.Tools.StructuredSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import LangChain.Core.Tools.Base (ArgSpec (..), argsSchema)
import Test.Hspec (Spec, describe, it, shouldBe)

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

-- | The tests of a structured tool.
spec :: Spec
spec = describe "LangChain.Core.Tools.Structured" $ do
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
