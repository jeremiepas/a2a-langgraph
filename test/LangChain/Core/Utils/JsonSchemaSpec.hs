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

-- | The schema of the mixed-reference scenario.
mixedReferenceSchema :: Value
mixedReferenceSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "data"
              .= object
                [ "$ref" .= ("#/$defs/BaseType" :: Text)
                , "description" .= ("Additional description" :: Text)
                , "example" .= ("some example" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "BaseType"
              .= object
                [ "type" .= ("string" :: Text)
                , "minLength" .= (1 :: Int)
                ]
          ]
    ]

-- | The schema the mixed reference merges to, the extra keys winning.
mixedReferenceExpected :: Value
mixedReferenceExpected =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "data"
              .= object
                [ "type" .= ("string" :: Text)
                , "minLength" .= (1 :: Int)
                , "description" .= ("Additional description" :: Text)
                , "example" .= ("some example" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "BaseType"
              .= object
                [ "type" .= ("string" :: Text)
                , "minLength" .= (1 :: Int)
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
    it "merges BaseType with description and example, the extra keys winning" $ do
      dereferenceRefs mixedReferenceSchema Nothing
        `shouldBe` Right mixedReferenceExpected
