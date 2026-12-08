module LangChain.Core.Utils.JsonSchemaSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import LangChain.Core.Utils.JsonSchema
  ( JsonSchemaError (..)
  , dereferenceRefs
  )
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

-- | The schema of the circular-reference scenario.
--
-- The @User@ definition has a @friend@ property that refers back to @User@.
userCycleSchema :: Value
userCycleSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "user"
              .= object
                [ "$ref" .= ("#/$defs/User" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "User"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "friend"
                          .= object
                            [ "$ref" .= ("#/$defs/User" :: Text)
                            ]
                      ]
                ]
          ]
    ]

-- | The cycle is broken at the repeated reference, which keeps only its
-- non-reference keys, while the @$defs@ section is left in place.
userCycleExpected :: Value
userCycleExpected =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "user"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "friend" .= object []
                      ]
                ]
          ]
    , "$defs"
        .= object
          [ "User"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "friend"
                          .= object
                            [ "$ref" .= ("#/$defs/User" :: Text)
                            ]
                      ]
                ]
          ]
    ]

-- | The schema of the deep-mode scenario, whose @$defs@ section names another
-- definition.
nestedReferenceSchema :: Value
nestedReferenceSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "info"
              .= object
                [ "$ref" .= ("#/$defs/info" :: Text)
                ]
          ]
    , "$defs"
        .= object
          [ "name"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          , "info"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "age" .= ("int" :: Text)
                      , "name"
                          .= object
                            [ "$ref" .= ("#/$defs/name" :: Text)
                            ]
                      ]
                ]
          ]
    ]

-- | With an explicit empty skip list every key is walked, so the reference
-- inside the @$defs@ section is inlined as well.
nestedReferenceExpectedDeep :: Value
nestedReferenceExpectedDeep =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "info"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "age" .= ("int" :: Text)
                      , "name"
                          .= object
                            [ "type" .= ("string" :: Text)
                            ]
                      ]
                ]
          ]
    , "$defs"
        .= object
          [ "name"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          , "info"
              .= object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= object
                      [ "age" .= ("int" :: Text)
                      , "name"
                          .= object
                            [ "type" .= ("string" :: Text)
                            ]
                      ]
                ]
          ]
    ]

-- | The schema of the missing-definition scenario.
--
-- The @value@ property refers to a definition that the @$defs@ section does not
-- contain.
missingReferenceSchema :: Value
missingReferenceSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "value"
              .= object
                [ "$ref" .= ("#/$defs/missing" :: Text)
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

-- | The schema of the non-fragment scenario.
--
-- The @value@ property refers to @$defs\/name@, a path that does not start with
-- @#@ and is therefore not a URI fragment.
notFragmentReferenceSchema :: Value
notFragmentReferenceSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "value"
              .= object
                [ "$ref" .= ("$defs/name" :: Text)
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
    it "merges BaseType with description and example, the extra keys winning" $ do
      dereferenceRefs mixedReferenceSchema Nothing
        `shouldBe` Right mixedReferenceExpected
    it "terminates the User/friend cycle and keeps the non-reference keys" $ do
      dereferenceRefs userCycleSchema Nothing
        `shouldBe` Right userCycleExpected
    it "walks every key and fully inlines the schema when the skip list is Just []" $ do
      dereferenceRefs nestedReferenceSchema (Just [])
        `shouldBe` Right nestedReferenceExpectedDeep
    it "returns ReferenceMissing for a missing definition" $ do
      dereferenceRefs missingReferenceSchema Nothing
        `shouldBe` Left (ReferenceMissing "#/$defs/missing")
    it "returns ReferenceNotFragment for a path that does not start with #" $ do
      dereferenceRefs notFragmentReferenceSchema Nothing
        `shouldBe` Left (ReferenceNotFragment "$defs/name")
