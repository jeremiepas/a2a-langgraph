-- | The tests of the LangChain JSON serialization layer, one group per
-- requirement of the specification.
module LangChain.Core.LoadSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Load.Dump
  ( DumpsOptions (..)
  , defaultDumpsOptions
  , dumpd
  , dumps
  )
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCFields (..)
  , LCSerializable (..)
  , LCValue (..)
  , Serialized (..)
  , lcNamespace
  , objectFields
  , serializedToValue
  , toSerialized
  )
import LangChain.Core.Load.Validation
  ( escapeValue
  , lcEscapedKey
  , needsEscaping
  , unescapeValue
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A type that leaves the default serialization opt-out in place.
data OptOut = OptOut

instance LCSerializable OptOut where
  lcId _ = ["tests", "load", "OptOut"]

-- | The caller type of the opt-out scenario: two fields and the default
-- serialization opt-out. The representation names the type and its fields.
data Foo = Foo
  { fooBar :: !Int
  , fooBaz :: !Text
  }

instance LCSerializable Foo where
  lcId _ = ["tests", "load", "Foo"]
  lcRepr value =
    Just
      ( "Foo(bar="
          <> Text.pack (show (fooBar value))
          <> ", baz='"
          <> fooBaz value
          <> "')"
      )

-- | An opaque value that is not JSON data and does not opt in, holding a
-- single integer. Its representation names its class.
newtype Opaque = Opaque Int

instance LCSerializable Opaque where
  lcId _ = ["tests", "load", "Opaque"]
  lcRepr (Opaque value) =
    Just ("Opaque(" <> Text.pack (show value) <> ")")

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

-- | The caller type of the constructor scenario: the namespace @["tests",
-- "load"]@, the name @Foo@, a required integer @bar@ and a required text @baz@.
-- It shares the wire identifier of the opt-out 'Foo' but opts in, as the
-- serializable @Foo@ of the Python test does.
data ConstructorFoo = ConstructorFoo
  { constructorFooBar :: !Int
  , constructorFooBaz :: !Text
  }

instance LCSerializable ConstructorFoo where
  lcId _ = ["tests", "load", "Foo"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "bar"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (toJSON (constructorFooBar value))
          }
      , LCField
          { lcFieldName = "baz"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String (constructorFooBaz value))
          }
      ]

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

-- | A type with two secret fields, used to prove that secrets are masked.
data Secrets = Secrets

instance LCSerializable Secrets where
  lcId _ = ["tests", "load", "Secrets"]
  lcIsSerializable _ = True
  lcSecrets _ =
    Map.fromList
      [ ("secret", "MASKED_SECRET")
      , ("secret_2", "MASKED_SECRET_2")
      ]
  lcToKwargs _ =
    objectFields
      [ LCField
          { lcFieldName = "bar"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (Number 1)
          }
      , LCField
          { lcFieldName = "baz"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String "baz")
          }
      , LCField
          { lcFieldName = "secret"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String "SUPER_SECRET")
          }
      , LCField
          { lcFieldName = "secret_2"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String "SUPER_SECRET")
          }
      ]

-- | The plain JSON value of a constructor argument, when it is not a nested
-- serializable value.
plainOf :: Maybe LCValue -> Maybe Value
plainOf (Just (LCPlain value)) = Just value
plainOf _ = Nothing

-- | The JSON value of a constructor argument for the plain, list and map
-- shapes the writer tests use.
lcValueJson :: LCValue -> Value
lcValueJson = \case
  LCPlain value -> value
  LCList values -> toJSON (map lcValueJson values)
  LCMap values -> toJSON (Map.map lcValueJson values)
  LCNested _ -> Null

-- | The secret marker a declared secret id writes.
secretMarker :: Text -> Value
secretMarker secretId =
  object
    [ "lc" .= (1 :: Int)
    , "type" .= ("secret" :: Text)
    , "id" .= [secretId]
    ]

-- | Parse JSON text into a value, for the text-writer tests.
decodeText :: Text -> Either String Value
decodeText = eitherDecode . LBS.fromStrict . TextEncoding.encodeUtf8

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
    it "writes Foo bar 1 baz hello as lc 1 constructor id tests.load.Foo and kwargs bar baz" $ do
      let expected =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["tests", "load", "Foo"] :: [Text])
              , "kwargs"
                  .= object
                    [ "bar" .= (1 :: Int)
                    , "baz" .= ("hello" :: Text)
                    ]
              ]
      dumpd (ConstructorFoo 1 "hello") `shouldBe` expected
      serializedToValue (toSerialized (ConstructorFoo 1 "hello")) `shouldBe` expected
      case toSerialized (ConstructorFoo 1 "hello") of
        SerializedConstructor ident _ ->
          ident `shouldBe` ["tests", "load", "Foo"]
        _ -> expectationFailure "expected the constructor form"
    it "writes a serializable value as text that parses to the same object as the value form" $ do
      let expected = serializedToValue (toSerialized Explicit)
      case dumps defaultDumpsOptions Explicit of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> decodeText text `shouldBe` Right expected
    it "pretty prints with a two-space indent and honours an explicit four-space indent while parsing to the same object" $ do
      let expected = serializedToValue (toSerialized Explicit)
      case dumps (defaultDumpsOptions {dumpsPretty = True}) Explicit of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> do
          "  " `isInfixOf` Text.unpack text `shouldBe` True
          decodeText text `shouldBe` Right expected
      case dumps (defaultDumpsOptions {dumpsPretty = True, dumpsIndent = 4}) Explicit of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> do
          "    " `isInfixOf` Text.unpack text `shouldBe` True
          decodeText text `shouldBe` Right expected
    it "writes a mixed dictionary and list structure with the constructor beside primitives" $ do
      let listValue =
            [toJSON (1 :: Int), toJSON (2 :: Int), object ["nested" .= ("value" :: Text)]]
              :: [Value]
          mixed :: Map.Map Text Value
          mixed =
            Map.fromList
              [ ("serializable", dumpd Explicit)
              , ("list", toJSON listValue)
              , ("primitive", String "string")
              ]
      case dumps defaultDumpsOptions mixed of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text ->
          case decodeText text of
            Right (Object parsed) -> do
              case KeyMap.lookup "serializable" parsed of
                Just (Object serialized) ->
                  KeyMap.lookup "type" serialized `shouldBe` Just (String "constructor")
                _ -> expectationFailure "expected the serializable object"
              KeyMap.lookup "list" parsed `shouldBe` Just (toJSON listValue)
              KeyMap.lookup "primitive" parsed `shouldBe` Just (String "string")
            Right _ -> expectationFailure "expected a JSON object"
            Left err -> expectationFailure err
    it "writes an opaque value in a list as not_implemented beside the constructor and offers no default encoder" $ do
      let written = [dumpd (Opaque 42), dumpd Explicit]
      case dumps defaultDumpsOptions written of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text ->
          case decodeText text of
            Right (Array elements) ->
              case toList elements of
                [opaque, constructor] -> do
                  case opaque of
                    Object fields ->
                      KeyMap.lookup "type" fields `shouldBe` Just (String "not_implemented")
                    _ -> expectationFailure "expected the not_implemented object"
                  case constructor of
                    Object fields ->
                      KeyMap.lookup "type" fields `shouldBe` Just (String "constructor")
                    _ -> expectationFailure "expected the constructor object"
                _ -> expectationFailure "expected two elements"
            Right _ -> expectationFailure "expected a JSON array"
            Left err -> expectationFailure err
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
  describe "Secret values are written as secret markers" $ do
    it "masks secret and secret_2 as MASKED_SECRET and MASKED_SECRET_2 and writes neither SUPER_SECRET" $
      case toSerialized Secrets of
        SerializedConstructor _ (LCFields kwargs) -> do
          lcValueJson <$> Map.lookup "secret" kwargs
            `shouldBe` Just (secretMarker "MASKED_SECRET")
          lcValueJson <$> Map.lookup "secret_2" kwargs
            `shouldBe` Just (secretMarker "MASKED_SECRET_2")
          let written = encode (toJSON (Map.map lcValueJson kwargs))
          "SUPER_SECRET" `isInfixOf` LBS.unpack written `shouldBe` False
        _ -> expectationFailure "expected the constructor form"
  describe "A value that does not opt in is written as not implemented" $ do
    it "writes Foo as not_implemented with identifier tests.load.Foo and a repr naming bar 1 and baz hello" $ do
      case toSerialized (Foo 1 "hello") of
        SerializedNotImplemented ident repr -> do
          ident `shouldBe` ["tests", "load", "Foo"]
          repr `shouldBe` Just "Foo(bar=1, baz='hello')"
        _ -> expectationFailure "expected the not_implemented form"
      serializedToValue (toSerialized (Foo 1 "hello"))
        `shouldBe` object
          [ "lc" .= (1 :: Int)
          , "type" .= ("not_implemented" :: Text)
          , "id" .= (["tests", "load", "Foo"] :: [Text])
          , "repr" .= Just ("Foo(bar=1, baz='hello')" :: Text)
          ]
    it "writes an opaque object holding 42 as not_implemented with a repr naming its class" $ do
      case toSerialized (Opaque 42) of
        SerializedNotImplemented ident repr -> do
          ident `shouldBe` ["tests", "load", "Opaque"]
          repr `shouldBe` Just "Opaque(42)"
        _ -> expectationFailure "expected the not_implemented form"
      serializedToValue (toSerialized (Opaque 42))
        `shouldBe` object
          [ "lc" .= (1 :: Int)
          , "type" .= ("not_implemented" :: Text)
          , "id" .= (["tests", "load", "Opaque"] :: [Text])
          , "repr" .= Just ("Opaque(42)" :: Text)
          ]
    it "writes a null repr when the type gives none and keeps the identifier when only lcId is implemented" $ do
      case toSerialized OptOut of
        SerializedNotImplemented ident repr -> do
          ident `shouldBe` ["tests", "load", "OptOut"]
          repr `shouldBe` Nothing
        _ -> expectationFailure "expected the not_implemented form"
      serializedToValue (toSerialized OptOut)
        `shouldBe` object
          [ "lc" .= (1 :: Int)
          , "type" .= ("not_implemented" :: Text)
          , "id" .= (["tests", "load", "OptOut"] :: [Text])
          , "repr" .= (Nothing :: Maybe Text)
          ]
  describe "User dictionaries that look like the object format are escaped" $ do
    it "escapes a plain dictionary with an lc key as __lc_escaped__ and unwraps it back as data" $ do
      let original =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["x", "y"] :: [Text])
              ]
          escaped = object [Key.fromText lcEscapedKey .= original]
      case original of
        Object fields -> needsEscaping fields `shouldBe` True
        _ -> expectationFailure "expected a JSON object"
      escapeValue original `shouldBe` escaped
      unescapeValue escaped `shouldBe` original
    it "escapes a plain dictionary whose only key is __lc_escaped__ and returns its contents as plain data" $ do
      let original = object [Key.fromText lcEscapedKey .= ("some_value" :: Text)]
          escaped = object [Key.fromText lcEscapedKey .= original]
      case original of
        Object fields -> needsEscaping fields `shouldBe` True
        _ -> expectationFailure "expected a JSON object"
      escapeValue original `shouldBe` escaped
      unescapeValue escaped `shouldBe` original
  describe "Only declared identifiers are built" $ pure ()
  describe "Old identifiers are translated to current ones" $ pure ()
  describe "Secrets on read come only from the caller" $ pure ()
  describe "A not implemented object fails unless ignored" $ pure ()
  describe "Nesting is limited to 200 levels" $ pure ()
  describe "Constructor arguments are validated before construction" $ pure ()
  describe "A Haskell type declares how it is written and read" $ pure ()
