module LangChain.Core.Utils.JsonSchemaSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import LangChain.Core.Utils.JsonSchema (dereferenceRefs)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The schema of the single-reference scenario.
singleReferenceSchema :: Value
singleReferenceSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "first_name"
              .= object
                [ "$ref" .= ("#/$defs/name" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "name"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          ]
    ]

-- | The schema the reference inlines to, with the definition kept in place.
singleReferenceExpected :: Value
singleReferenceExpected =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "first_name"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "name"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          ]
    ]

-- | The tests of JSON schema reference resolution.
spec :: Spec
spec = describe "LangChain.Core.Utils.JsonSchema" $ do
  describe "dereferenceRefs" $ do
    it "inlines #/$defs/name and leaves the $defs section unchanged" $ do
      dereferenceRefs singleReferenceSchema Nothing
        `shouldBe` Right singleReferenceExpected
