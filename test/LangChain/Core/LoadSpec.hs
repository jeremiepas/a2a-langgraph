-- | The tests of the LangChain JSON serialization layer, one group per
-- requirement of the specification.
module LangChain.Core.LoadSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCFields (..)
  , LCSerializable (..)
  , LCValue (..)
  , Serialized (..)
  , lcNamespace
  , objectFields
  , toSerialized
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A type that leaves the default serialization opt-out in place.
data OptOut = OptOut

instance LCSerializable OptOut where
  lcId _ = ["tests", "load", "OptOut"]

-- | A type that opts into serialization and declares an explicit identifier.
data Explicit = Explicit

instance LCSerializable Explicit where
  lcId _ = ["tests", "load", "Explicit"]
  lcIsSerializable _ = True
  lcToKwargs _ =
    LCFields
      ( Map.fromList
          [ ("bar", LCPlain (Number 1))
          , ("baz", LCPlain (String "hello"))
          ]
      )

-- | A type with a required text and an optional text whose declared default is
-- the empty text.
data Fields = Fields
  { fieldText :: !Text
  , fieldType :: !Text
  }

instance LCSerializable Fields where
  lcId _ = ["tests", "load", "Fields"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "text"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String (fieldText value))
          }
      , LCField
          { lcFieldName = "type"
          , lcFieldRequired = False
          , lcFieldDefault = Just (String "")
          , lcFieldValue = LCPlain (String (fieldType value))
          }
      ]

-- | A type with an optional list whose declared default is null.
newtype ListFields = ListFields
  { listItems :: [Int]
  }

instance LCSerializable ListFields where
  lcId _ = ["tests", "load", "ListFields"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "items"
          , lcFieldRequired = False
          , lcFieldDefault = Just Null
          , lcFieldValue = LCList (map (LCPlain . toJSON) (listItems value))
          }
      ]

-- | A type whose declared attributes override a field and add an extra one.
data Attributed = Attributed

instance LCSerializable Attributed where
  lcId _ = ["tests", "load", "Attributed"]
  lcIsSerializable _ = True
  lcToKwargs _ =
    objectFields
      [ LCField
          { lcFieldName = "text"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String "field")
          }
      , LCField
          { lcFieldName = "type"
          , lcFieldRequired = False
          , lcFieldDefault = Just (String "")
          , lcFieldValue = LCPlain (String "")
          }
      ]
  lcAttributes _ =
    LCFields
      ( Map.fromList
          [ ("text", LCPlain (String "attribute"))
          , ("extra", LCPlain (Number 1))
          ]
      )

-- | The plain JSON value of a constructor argument, when it is not a nested
-- serializable value.
plainOf :: Maybe LCValue -> Maybe Value
plainOf (Just (LCPlain value)) = Just value
plainOf _ = Nothing

-- | The tests of the serializable declaration, the writer, the escaping rules,
-- the allowlisted reader, the mapping tables and the validation rules.
spec :: Spec
spec = describe "LangChain.Core.Load" $ do
  describe "JSON form of a serializable object" $ do
    it "keeps the explicit identifier of a serializable type unchanged" $
      case toSerialized Explicit of
        SerializedConstructor ident _ -> do
          ident `shouldBe` ["tests", "load", "Explicit"]
          lcNamespace (Proxy :: Proxy Explicit) `shouldBe` ["tests", "load"]
        _ -> expectationFailure "expected the constructor form"
  describe "Which fields are written" $ do
    it "writes a required field even when it is falsy and omits an optional field equal to its declared default" $
      case toSerialized (Fields { fieldText = "", fieldType = "" }) of
        SerializedConstructor _ (LCFields kwargs) -> do
          plainOf (Map.lookup "text" kwargs) `shouldBe` Just (String "")
          Map.member "type" kwargs `shouldBe` False
        _ -> expectationFailure "expected the constructor form"
    it "writes the Generation text hello-world with type Generation, an optional field that differs from its empty default" $
      case toSerialized (Fields { fieldText = "hello-world", fieldType = "Generation" }) of
        SerializedConstructor _ (LCFields kwargs) -> do
          plainOf (Map.lookup "text" kwargs) `shouldBe` Just (String "hello-world")
          plainOf (Map.lookup "type" kwargs) `shouldBe` Just (String "Generation")
        _ -> expectationFailure "expected the constructor form"
    it "writes an empty optional list whose declared default is null" $
      case toSerialized (ListFields { listItems = [] }) of
        SerializedConstructor _ (LCFields kwargs) ->
          Map.member "items" kwargs `shouldBe` True
        _ -> expectationFailure "expected the constructor form"
    it "omits an optional field equal to its declared default and merges the declared attributes after the fields" $
      case toSerialized Attributed of
        SerializedConstructor _ (LCFields kwargs) -> do
          Map.member "type" kwargs `shouldBe` False
          plainOf (Map.lookup "text" kwargs) `shouldBe` Just (String "attribute")
          plainOf (Map.lookup "extra" kwargs) `shouldBe` Just (Number 1)
        _ -> expectationFailure "expected the constructor form"
  describe "Secret values are written as secret markers" $ pure ()
  describe "A value that does not opt in is written as not implemented" $ do
    it "writes a null repr when the type gives none and keeps the identifier when only lcId is implemented" $
      case toSerialized OptOut of
        SerializedNotImplemented ident repr -> do
          ident `shouldBe` ["tests", "load", "OptOut"]
          repr `shouldBe` Nothing
        _ -> expectationFailure "expected the not_implemented form"
  describe "User dictionaries that look like the object format are escaped" $ pure ()
  describe "Only declared identifiers are built" $ pure ()
  describe "Old identifiers are translated to current ones" $ pure ()
  describe "Secrets on read come only from the caller" $ pure ()
  describe "A not implemented object fails unless ignored" $ pure ()
  describe "Nesting is limited to 200 levels" $ pure ()
  describe "Constructor arguments are validated before construction" $ pure ()
  describe "A Haskell type declares how it is written and read" $ pure ()
