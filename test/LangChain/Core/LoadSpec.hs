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
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Load.Dump
  ( DumpsOptions (..)
  , defaultDumpsOptions
  , dumpd
  , dumps
  )
import LangChain.Core.Load.Load
  ( LoadPolicy (..)
  , Registry (..)
  , RegistryEntry (..)
  , corePolicy
  , coreRegistry
  , defaultInitValidator
  , defaultPolicy
  , emptyRegistry
  , load
  , loadAs
  , loadData
  , loads
  , loadsAs
  , messagesPolicy
  , messagesRegistry
  , registryFromTypes
  , registryLookup
  , withIgnoreUnserializableFields
  , withMaxDepth
  , withSecrets
  , withType
  , withValidator
  )
import LangChain.Core.Load.Mapping
  ( IdMap (..)
  , allMappings
  , jsSerializableMapping
  , legacyIdsFor
  , ogSerializableMapping
  , oldCoreNamespacesMapping
  , resolveId
  , serializableMapping
  , withMapping
  )
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCFields (..)
  , LCId
  , LCSerializable (..)
  , LCValue (..)
  , Loaded (..)
  , LoadError (..)
  , Serialized (..)
  , SomeSerializable (..)
  , fromLoaded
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
import LangChain.Core.Agents
  ( AgentAction
  , AgentActionMessageLog
  , AgentFinish
  , agentAction
  )
import LangChain.Core.Messages
  ( AIMessage
  , AIMessageChunk
  , BaseMessage
  , ChatMessage
  , ChatMessageChunk
  , Content (..)
  , FunctionMessage
  , FunctionMessageChunk
  , HumanMessage
  , HumanMessageChunk
  , RemoveMessage
  , SystemMessage
  , SystemMessageChunk
  , ToolMessage
  , ToolMessageChunk
  , aiMessage
  , newRemoveMessage
  )
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration
  , ChatGenerationChunk
  )
import LangChain.Core.Outputs.Generation (Generation (..), GenerationChunk)
import LangChain.Core.Runnables.Passthrough (RunnablePick (..))
import qualified LangChain.Core.Load as LC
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
  deriving stock (Eq, Show)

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

-- | The caller type of the registry scenarios: namespace @["my", "app"]@, the
-- name @Point@, an integer @x@ and an integer @y@, with a decoder from the
-- constructor arguments.
data Point = Point
  { pointX :: !Int
  , pointY :: !Int
  }
  deriving stock (Eq, Show)

instance LCSerializable Point where
  lcId _ = ["my", "app", "Point"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "x"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (toJSON (pointX value))
          }
      , LCField
          { lcFieldName = "y"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (toJSON (pointY value))
          }
      ]
  lcFromKwargs kwargs = do
    x <- expectInt "x" kwargs
    y <- expectInt "y" kwargs
    Right (Point x y)

-- | The caller type of the integration round trip: its one constructor
-- argument @payload@ is a plain dictionary that holds a serializable 'Point'
-- and a list of plain dictionaries.
data NestedPayload = NestedPayload
  { nestedPayloadPoint :: !Point
  , nestedPayloadItems :: ![Value]
  }
  deriving stock (Eq, Show)

instance LCSerializable NestedPayload where
  lcId _ = ["tests", "load", "NestedPayload"]
  lcIsSerializable _ = True
  lcToKwargs value =
    LCFields
      ( Map.fromList
          [ ( "payload"
            , LCMap
                ( Map.fromList
                    [ ( "object"
                      , LCNested (SomeSerializable (nestedPayloadPoint value))
                      )
                    , ( "items"
                      , LCList (map LCPlain (nestedPayloadItems value))
                      )
                    ]
                )
            )
          ]
      )
  lcFromKwargs kwargs = do
    payload <- expectMap "payload" kwargs
    point <- case Map.lookup "object" payload of
      Just loaded -> fromLoaded loaded
      Nothing -> Left (LCInvalidShape "object")
    items <- case Map.lookup "items" payload of
      Just (LoadedArray values) -> traverse expectPlainValue (toList values)
      _ -> Left (LCInvalidShape "items")
    Right (NestedPayload point items)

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

-- | A message-like serializable type whose additional arguments hold
-- caller-provided dictionaries. It proves that user data in a constructor
-- argument is escaped when written and comes back as data when read.
data EscapingMessage = EscapingMessage
  { escapingMessageContent :: !Text
  , escapingMessageAdditional :: !(Map.Map Text Value)
  }

instance LCSerializable EscapingMessage where
  lcId _ = ["tests", "load", "EscapingMessage"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "content"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String (escapingMessageContent value))
          }
      , LCField
          { lcFieldName = "additional_kwargs"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (toJSON (escapingMessageAdditional value))
          }
      ]
  lcFromKwargs kwargs = do
    content <- expectText "content" kwargs
    additional <- expectObject "additional_kwargs" kwargs
    Right (EscapingMessage content additional)

-- | A serializable value holding a nested serializable object, a plain list and
-- a primitive, used to prove that the writer keeps each in its constructor or
-- JSON form.
data MixedStructure = MixedStructure

instance LCSerializable MixedStructure where
  lcId _ = ["tests", "load", "MixedStructure"]
  lcIsSerializable _ = True
  lcToKwargs _ =
    LCFields
      ( Map.fromList
          [ ("serializable", LCNested (SomeSerializable Explicit))
          , ( "list"
            , LCList
                [ LCPlain (toJSON (1 :: Int))
                , LCPlain (toJSON (2 :: Int))
                , LCPlain (object ["nested" .= ("value" :: Text)])
                ]
            )
          , ("primitive", LCPlain (String "string"))
          ]
      )

-- | A serializable value whose constructor argument is a list holding a value
-- that does not opt in beside one that does.
data MixedList = MixedList

instance LCSerializable MixedList where
  lcId _ = ["tests", "load", "MixedList"]
  lcIsSerializable _ = True
  lcToKwargs _ =
    LCFields
      ( Map.fromList
          [ ( "values"
            , LCList
                [ LCNested (SomeSerializable (Opaque 42))
                , LCNested (SomeSerializable Explicit)
                ]
            )
          ]
      )

-- | The target of the caller-added mapping scenario, with the same constructor
-- arguments as the old @Foo@.
data Foo2 = Foo2
  { foo2Bar :: !Int
  , foo2Baz :: !Text
  }
  deriving stock (Eq, Show)

instance LCSerializable Foo2 where
  lcId _ = ["tests", "load", "Foo2"]
  lcIsSerializable _ = True
  lcToKwargs value =
    objectFields
      [ LCField
          { lcFieldName = "bar"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (toJSON (foo2Bar value))
          }
      , LCField
          { lcFieldName = "baz"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCPlain (String (foo2Baz value))
          }
      ]
  lcFromKwargs kwargs = do
    bar <- expectInt "bar" kwargs
    baz <- expectText "baz" kwargs
    Right (Foo2 bar baz)

-- | A type whose identifier is the bare root @["langchain"]@, used to prove
-- that the root is not a valid namespace even when a registry declares it.
data RootIdentifier

instance LCSerializable RootIdentifier where
  lcId _ = ["langchain"]
  lcIsSerializable _ = True

-- | A type whose first identifier segment is outside the default namespaces,
-- used to prove the namespace check of the reader.
data ForeignIdentifier

instance LCSerializable ForeignIdentifier where
  lcId _ = ["tests", "load", "ForeignIdentifier"]
  lcIsSerializable _ = True

-- | The JSON value of a loaded value, when it holds no serializable object.
loadedToValue :: Loaded -> Maybe Value
loadedToValue = \case
  LoadedNull -> Just Null
  LoadedBool value -> Just (Bool value)
  LoadedNumber value -> Just (Number value)
  LoadedString value -> Just (String value)
  LoadedArray values -> toJSON <$> traverse loadedToValue (toList values)
  LoadedObject fields ->
    Object . KeyMap.fromList
      <$> traverse
        (\(key, value) -> (,) (Key.fromText key) <$> loadedToValue value)
        (Map.toList fields)
  LoadedSerializable _ -> Nothing

-- | Read a required text constructor argument.
expectText :: Text -> Map.Map Text Loaded -> Either LoadError Text
expectText name kwargs = case Map.lookup name kwargs of
  Just (LoadedString value) -> Right value
  _ -> Left (LCInvalidShape name)

-- | Read a required integer constructor argument.
expectInt :: Text -> Map.Map Text Loaded -> Either LoadError Int
expectInt name kwargs = case Map.lookup name kwargs of
  Just (LoadedNumber value) -> Right (truncate value)
  _ -> Left (LCInvalidShape name)

-- | Read a required object constructor argument as plain JSON data.
expectObject :: Text -> Map.Map Text Loaded -> Either LoadError (Map.Map Text Value)
expectObject name kwargs = case Map.lookup name kwargs of
  Just (LoadedObject fields) ->
    Map.fromList <$> traverse expectField (Map.toList fields)
  _ -> Left (LCInvalidShape name)
  where
    expectField (field, loaded) = case loadedToValue loaded of
      Just value -> Right (field, value)
      Nothing -> Left (LCNotSerializable ["tests", "load", "EscapingMessage"])

-- | Read a required object constructor argument as loaded fields.
expectMap :: Text -> Map.Map Text Loaded -> Either LoadError (Map.Map Text Loaded)
expectMap name kwargs = case Map.lookup name kwargs of
  Just (LoadedObject fields) -> Right fields
  _ -> Left (LCInvalidShape name)

-- | Read a loaded value as plain JSON data, refusing a nested serializable
-- object.
expectPlainValue :: Loaded -> Either LoadError Value
expectPlainValue loaded = case loadedToValue loaded of
  Just value -> Right value
  Nothing -> Left (LCNotSerializable ["tests", "load", "NestedPayload"])

-- | Whether a JSON value still carries the escape sentinel key anywhere.
containsEscapedKey :: Value -> Bool
containsEscapedKey = \case
  Object fields ->
    KeyMap.member (Key.fromText lcEscapedKey) fields
      || any containsEscapedKey (map snd (KeyMap.toList fields))
  Array values -> any containsEscapedKey (toList values)
  _ -> False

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

-- | The old-to-current rows of a mapping table.
idMapRows :: IdMap -> [(LCId, LCId)]
idMapRows (IdMap mapping) = Map.toList mapping

-- | Parse JSON text into a value, for the text-writer tests.
decodeText :: Text -> Either String Value
decodeText = eitherDecode . LBS.fromStrict . TextEncoding.encodeUtf8

-- | A JSON value nested exactly the given number of dictionaries deep, with the
-- text @leaf@ at the centre. Each level is the dictionary @{"a": <inner>}@.
nestedDictionary :: Int -> Value
nestedDictionary depth =
  foldr (\_ inner -> object ["a" .= inner]) (String "leaf") [1 .. depth]

-- | A JSON value nested exactly the given number of lists deep, with the text
-- @leaf@ at the centre. Each level is the single-element list @[<inner>]@.
nestedList :: Int -> Value
nestedList depth =
  foldr (\_ inner -> toJSON [inner]) (String "leaf") [1 .. depth]

-- | Assert that a read is refused as nested too deep with the expected limit.
expectTooDeep :: Int -> Either LoadError Loaded -> IO ()
expectTooDeep limit result = case result of
  Left (LCTooDeep actual) -> actual `shouldBe` limit
  Left err -> expectationFailure ("unexpected load error: " <> show err)
  Right _ -> expectationFailure "expected the value to be refused as nested too deep"

-- | The current identifiers of the nine modern message types.
modernMessageIdentifiers :: [LCId]
modernMessageIdentifiers =
  [ ["langchain_core", "messages", "ai", "AIMessage"]
  , ["langchain_core", "messages", "ai", "AIMessageChunk"]
  , ["langchain_core", "messages", "human", "HumanMessage"]
  , ["langchain_core", "messages", "human", "HumanMessageChunk"]
  , ["langchain_core", "messages", "system", "SystemMessage"]
  , ["langchain_core", "messages", "system", "SystemMessageChunk"]
  , ["langchain_core", "messages", "tool", "ToolMessage"]
  , ["langchain_core", "messages", "tool", "ToolMessageChunk"]
  , ["langchain_core", "messages", "modifier", "RemoveMessage"]
  ]

-- | The current identifiers of the core types the @messages@ set excludes.
coreOnlyIdentifiers :: [LCId]
coreOnlyIdentifiers =
  [ ["langchain_core", "messages", "base", "BaseMessage"]
  , ["langchain_core", "messages", "chat", "ChatMessage"]
  , ["langchain_core", "messages", "chat", "ChatMessageChunk"]
  , ["langchain_core", "messages", "function", "FunctionMessage"]
  , ["langchain_core", "messages", "function", "FunctionMessageChunk"]
  , ["langchain_core", "outputs", "generation", "Generation"]
  , ["langchain_core", "outputs", "generation", "GenerationChunk"]
  , ["langchain_core", "outputs", "chat_generation", "ChatGeneration"]
  , ["langchain_core", "outputs", "chat_generation", "ChatGenerationChunk"]
  , ["langchain_core", "agents", "AgentAction"]
  , ["langchain_core", "agents", "AgentActionMessageLog"]
  , ["langchain_core", "agents", "AgentFinish"]
  ]

-- | The current identifiers of the serializable runnable types.
runnableIdentifiers :: [LCId]
runnableIdentifiers =
  [ ["langchain_core", "runnables", "passthrough", "RunnablePick"]
  ]

-- | The current identifiers of every type the core registry declares.
portedIdentifiers :: [LCId]
portedIdentifiers =
  modernMessageIdentifiers <> coreOnlyIdentifiers <> runnableIdentifiers

-- | The identifiers the ported types declare in their 'LCSerializable'
-- instances. Reading each from its instance, rather than copying the mapping
-- table, means a wrong declaration makes the mapping check fail.
declaredPortedIdentifiers :: [LCId]
declaredPortedIdentifiers =
  [ lcId (Proxy :: Proxy AIMessage)
  , lcId (Proxy :: Proxy AIMessageChunk)
  , lcId (Proxy :: Proxy BaseMessage)
  , lcId (Proxy :: Proxy ChatMessage)
  , lcId (Proxy :: Proxy ChatMessageChunk)
  , lcId (Proxy :: Proxy FunctionMessage)
  , lcId (Proxy :: Proxy FunctionMessageChunk)
  , lcId (Proxy :: Proxy HumanMessage)
  , lcId (Proxy :: Proxy HumanMessageChunk)
  , lcId (Proxy :: Proxy RemoveMessage)
  , lcId (Proxy :: Proxy SystemMessage)
  , lcId (Proxy :: Proxy SystemMessageChunk)
  , lcId (Proxy :: Proxy ToolMessage)
  , lcId (Proxy :: Proxy ToolMessageChunk)
  , lcId (Proxy :: Proxy Generation)
  , lcId (Proxy :: Proxy GenerationChunk)
  , lcId (Proxy :: Proxy ChatGeneration)
  , lcId (Proxy :: Proxy ChatGenerationChunk)
  , lcId (Proxy :: Proxy AgentAction)
  , lcId (Proxy :: Proxy AgentActionMessageLog)
  , lcId (Proxy :: Proxy AgentFinish)
  , lcId (Proxy :: Proxy RunnablePick)
  ]

-- | The current identifier of every row of the four mapping tables.
mappingCurrentIdentifiers :: Set.Set LCId
mappingCurrentIdentifiers =
  Set.fromList
    [ current
    | table <-
        [ serializableMapping
        , ogSerializableMapping
        , oldCoreNamespacesMapping
        , jsSerializableMapping
        ]
    , (_, current) <- idMapRows table
    ]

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
      case dumps defaultDumpsOptions MixedStructure of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text ->
          case decodeText text of
            Right (Object parsed) ->
              case KeyMap.lookup "kwargs" parsed of
                Just (Object kwargs) -> do
                  case KeyMap.lookup "serializable" kwargs of
                    Just (Object serialized) ->
                      KeyMap.lookup "type" serialized `shouldBe` Just (String "constructor")
                    _ -> expectationFailure "expected the serializable object"
                  KeyMap.lookup "list" kwargs `shouldBe` Just (toJSON listValue)
                  KeyMap.lookup "primitive" kwargs `shouldBe` Just (String "string")
                _ -> expectationFailure "expected the constructor arguments"
            Right _ -> expectationFailure "expected a JSON object"
            Left err -> expectationFailure err
    it "writes an opaque value in a list as not_implemented beside the constructor and offers no default encoder" $ do
      case dumps defaultDumpsOptions MixedList of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text ->
          case decodeText text of
            Right (Object parsed) ->
              case KeyMap.lookup "kwargs" parsed of
                Just (Object kwargs) ->
                  case KeyMap.lookup "values" kwargs of
                    Just (Array elements) ->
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
                    _ -> expectationFailure "expected a JSON array"
                _ -> expectationFailure "expected the constructor arguments"
            Right _ -> expectationFailure "expected a JSON object"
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
    it "escapes additional_kwargs.data as __lc_escaped__ and reads it back as the original dictionary with the message type allowed" $ do
      let original =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["x", "y"] :: [Text])
              ]
          escaped = object [Key.fromText lcEscapedKey .= original]
          message = EscapingMessage "Hello" (Map.fromList [("data", original)])
      case dumpd message of
        Object envelope ->
          case KeyMap.lookup "kwargs" envelope of
            Just (Object kwargs) -> do
              case KeyMap.lookup "additional_kwargs" kwargs of
                Just (Object additional) -> do
                  KeyMap.lookup "data" additional `shouldBe` Just escaped
                  case KeyMap.lookup "data" additional of
                    Just field -> loadedToValue (loadData field) `shouldBe` Just original
                    Nothing -> expectationFailure "expected the data argument"
                _ -> expectationFailure "expected the additional_kwargs object"
              case loadData (Object kwargs) of
                LoadedObject loadedKwargs ->
                  case lcFromKwargs loadedKwargs of
                    Right decoded ->
                      escapingMessageAdditional decoded
                        `shouldBe` Map.fromList [("data", original)]
                    Left err -> expectationFailure ("unexpected load error: " <> show err)
                _ -> expectationFailure "expected the loaded constructor arguments"
            _ -> expectationFailure "expected the constructor arguments"
        _ -> expectationFailure "expected a constructor object"
    it "escapes a nested dictionary and a list element and does not re-escape the contents of a wrapped dictionary" $ do
      let wrappedLc number =
            object
              [ Key.fromText lcEscapedKey
                  .= object ["lc" .= (number :: Int)]
              ]
          original =
            object
              [ "nested" .= object ["lc" .= (1 :: Int)]
              , "items"
                  .= [ object ["lc" .= (2 :: Int)]
                     , object ["plain" .= ("value" :: Text)]
                     ]
              ]
          expected =
            object
              [ "nested" .= wrappedLc 1
              , "items"
                  .= [ wrappedLc 2
                     , object ["plain" .= ("value" :: Text)]
                     ]
              ]
      dumpd original `shouldBe` expected
      unescapeValue (dumpd original) `shouldBe` original
      loadedToValue (loadData (dumpd original)) `shouldBe` Just original
      case dumpd (object ["lc" .= (1 :: Int)]) of
        Object wrapper ->
          case KeyMap.lookup (Key.fromText lcEscapedKey) wrapper of
            Just (Object contents) -> KeyMap.member "lc" contents `shouldBe` True
            _ -> expectationFailure "expected the wrapped dictionary"
        _ -> expectationFailure "expected a JSON object"
    it "double-escapes a dictionary whose only key is __lc_escaped__ and returns it as plain data" $ do
      let original = object [Key.fromText lcEscapedKey .= ("some_value" :: Text)]
          escaped = object [Key.fromText lcEscapedKey .= original]
          message = EscapingMessage "Hello" (Map.fromList [("data", original)])
      escapeValue original `shouldBe` escaped
      unescapeValue escaped `shouldBe` original
      case dumpd message of
        Object envelope ->
          case KeyMap.lookup "kwargs" envelope of
            Just (Object kwargs) ->
              case KeyMap.lookup "additional_kwargs" kwargs of
                Just (Object additional) ->
                  case KeyMap.lookup "data" additional of
                    Just field -> do
                      field `shouldBe` escaped
                      loadedToValue (loadData field) `shouldBe` Just original
                    Nothing -> expectationFailure "expected the data argument"
                _ -> expectationFailure "expected the additional_kwargs object"
            _ -> expectationFailure "expected the constructor arguments"
        _ -> expectationFailure "expected a constructor object"
    it "is idempotent and leaves a bare escape-key dictionary as data" $ do
      let nested =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["x", "y"] :: [Text])
              ]
          once = escapeValue nested
          bare = object [Key.fromText lcEscapedKey .= ("some_value" :: Text)]
      escapeValue once `shouldBe` once
      escapeValue (escapeValue bare) `shouldBe` escapeValue bare
      unescapeValue bare `shouldBe` bare
      unescapeValue once `shouldBe` nested
    it "escapes a fake secret marker by its lc key and never constructs the nested identifier" $ do
      let nested =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["langchain_core", "documents", "base", "Document"] :: [Text])
              , "kwargs" .= object ["page_content" .= ("injected" :: Text)]
              ]
          forged =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("secret" :: Text)
              , "id" .= [nested]
              ]
          escaped = object [Key.fromText lcEscapedKey .= forged]
          message = EscapingMessage "Hello" (Map.fromList [("metadata", forged)])
      case dumpd message of
        Object envelope ->
          case KeyMap.lookup "kwargs" envelope of
            Just (Object kwargs) ->
              case KeyMap.lookup "additional_kwargs" kwargs of
                Just (Object additional) ->
                  case KeyMap.lookup "metadata" additional of
                    Just field -> do
                      field `shouldBe` escaped
                      loadedToValue (loadData field) `shouldBe` Just forged
                    Nothing -> expectationFailure "expected the metadata argument"
                _ -> expectationFailure "expected the additional_kwargs object"
            _ -> expectationFailure "expected the constructor arguments"
        _ -> expectationFailure "expected a constructor object"
  describe "Only declared identifiers are built" $ do
    it "builds a type present in a registry from its declared decoder" $ do
      let registry = registryFromTypes [RegistryEntry (Proxy :: Proxy Point)]
      case registryLookup registry ["my", "app", "Point"] of
        Left err -> expectationFailure ("unexpected registry error: " <> show err)
        Right decoder ->
          case decoder (Map.fromList [("x", LoadedNumber 1), ("y", LoadedNumber 2)]) of
            Right loaded ->
              (fromLoaded loaded :: Either LoadError Point) `shouldBe` Right (Point 1 2)
            Left err -> expectationFailure ("unexpected decode error: " <> show err)
    it "adds a type with withType so a registry that started empty builds it" $ do
      let registry = withType (Proxy :: Proxy Point) emptyRegistry
      case registryLookup registry ["my", "app", "Point"] of
        Left err -> expectationFailure ("unexpected registry error: " <> show err)
        Right decoder ->
          case decoder (Map.fromList [("x", LoadedNumber 1), ("y", LoadedNumber 2)]) of
            Right loaded ->
              (fromLoaded loaded :: Either LoadError Point) `shouldBe` Right (Point 1 2)
            Left err -> expectationFailure ("unexpected decode error: " <> show err)
    it "refuses Foo with LCIdentifierNotAllowed naming tests.load.Foo when the registry is empty" $ do
      case registryLookup emptyRegistry ["tests", "load", "Foo"] of
        Left (LCIdentifierNotAllowed ident) ->
          ident `shouldBe` ["tests", "load", "Foo"]
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the empty registry to refuse the identifier"
      case load (defaultPolicy emptyRegistry) (dumpd (ConstructorFoo 1 "hello")) of
        Left (LCIdentifierNotAllowed ident) ->
          ident `shouldBe` ["tests", "load", "Foo"]
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the empty registry to refuse the loaded object"
    it "builds AIMessage content hello from langchain.schema.messages.AIMessage under the messages registry" $ do
      let payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain", "schema", "messages", "AIMessage"] :: [Text])
              , "kwargs" .= object ["content" .= ("hello" :: Text)]
              ]
      case load messagesPolicy payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "refuses langchain.chat_models.openai.ChatOpenAI under the messages registry" $ do
      let identifier = ["langchain", "chat_models", "openai", "ChatOpenAI"]
          payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (identifier :: [Text])
              , "kwargs" .= object ["model" .= ("gpt-4" :: Text)]
              ]
      case load messagesPolicy payload of
        Left (LCIdentifierNotAllowed refused) -> refused `shouldBe` identifier
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the messages registry to refuse the chat model"
    it "refuses the root identifier langchain and an identifier whose first segment is not in the allowed namespaces" $ do
      let rootPayload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["langchain"] :: [Text])
              , "kwargs" .= object []
              ]
          foreignPayload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["tests", "load", "ForeignIdentifier"] :: [Text])
              , "kwargs" .= object []
              ]
          rootPolicy =
            defaultPolicy
              (registryFromTypes [RegistryEntry (Proxy :: Proxy RootIdentifier)])
          foreignPolicy =
            defaultPolicy
              (registryFromTypes [RegistryEntry (Proxy :: Proxy ForeignIdentifier)])
      case load rootPolicy rootPayload of
        Left (LCInvalidNamespace ident) -> ident `shouldBe` ["langchain"]
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the root identifier to be refused"
      case load foreignPolicy foreignPayload of
        Left (LCInvalidNamespace ident) ->
          ident `shouldBe` ["tests", "load", "ForeignIdentifier"]
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the foreign namespace to be refused"
    it "refuses Point with LCIdentifierNotAllowed when the registry omits Point" $ do
      let registry = registryFromTypes [RegistryEntry (Proxy :: Proxy ConstructorFoo)]
      case registryLookup registry ["my", "app", "Point"] of
        Left (LCIdentifierNotAllowed ident) ->
          ident `shouldBe` ["my", "app", "Point"]
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the registry to refuse the unlisted identifier"
    it "keeps the named message and core registries as allowlists that refuse a caller type" $ do
      let identifier = ["tests", "load", "Point"]
      case registryLookup messagesRegistry identifier of
        Left (LCIdentifierNotAllowed ident) -> ident `shouldBe` identifier
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the messages registry to refuse the caller type"
      case registryLookup coreRegistry identifier of
        Left (LCIdentifierNotAllowed ident) -> ident `shouldBe` identifier
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the core registry to refuse the caller type"
  describe "The named registries hold every ported type" $ do
    let admits registry identifier =
          case registryLookup registry identifier of
            Left err -> expectationFailure ("unexpected registry error: " <> show err)
            Right _ -> pure ()
    it "admits the nine modern message identifiers in the messages registry" $ do
      registryIds messagesRegistry `shouldBe` Set.fromList modernMessageIdentifiers
      mapM_ (admits messagesRegistry) modernMessageIdentifiers
    it "admits every ported message, generation, agent and runnable type in the core registry" $ do
      registryIds coreRegistry `shouldBe` Set.fromList portedIdentifiers
      mapM_ (admits coreRegistry) portedIdentifiers
    it "round-trips AIMessage content hello through the messages policy" $ do
      let message = aiMessage (TextContent "hello")
          payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain", "schema", "messages", "AIMessage"] :: [Text])
              , "kwargs" .= object ["content" .= ("hello" :: Text)]
              ]
      loadAs messagesPolicy (dumpd message) `shouldBe` Right message
      loadAs messagesPolicy payload `shouldBe` Right message
    it "reads RemoveMessage msg-1 from the JavaScript identifier in the messages policy" $ do
      let message = newRemoveMessage "msg-1"
          payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain_core", "messages", "RemoveMessage"] :: [Text])
              , "kwargs" .= object ["id" .= ("msg-1" :: Text)]
              ]
      loadAs messagesPolicy (dumpd message) `shouldBe` Right message
      loadAs messagesPolicy payload `shouldBe` Right message
  describe "The core registry holds the runnable types" $ do
    let runnablePickId =
          ["langchain_core", "runnables", "passthrough", "RunnablePick"] :: [Text]
        pickPayload identifier =
          object
            [ "lc" .= (1 :: Int)
            , "type" .= ("constructor" :: Text)
            , "id" .= identifier
            , "kwargs" .= object ["keys" .= (["a"] :: [Text])]
            ]
    it "round-trips RunnablePick keys [a] through the core registry" $ do
      let pick = RunnablePick ["a"]
          expected =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= runnablePickId
              , "kwargs" .= object ["keys" .= (["a"] :: [Text])]
              ]
      dumpd pick `shouldBe` expected
      loadAs corePolicy (dumpd pick) `shouldBe` Right pick
      loadAs corePolicy expected `shouldBe` Right pick
    it "loads the old schema RunnablePick identifier through the core registry" $ do
      let oldIdentifier =
            ["langchain", "schema", "runnable", "RunnablePick"] :: [Text]
      loadAs corePolicy (pickPayload oldIdentifier)
        `shouldBe` Right (RunnablePick ["a"])
    it "holds a registry entry for every mapping row of a ported type" $ do
      let mappingTargets =
            Set.fromList
              [ current
              | (_, current) <-
                  concatMap
                    idMapRows
                    [ serializableMapping
                    , ogSerializableMapping
                    , oldCoreNamespacesMapping
                    , jsSerializableMapping
                    ]
              ]
          mappedPorted =
            Set.intersection (Set.fromList portedIdentifiers) mappingTargets
      Set.null mappedPorted `shouldBe` False
      mappedPorted `Set.isSubsetOf` registryIds coreRegistry `shouldBe` True
  describe "The core registry holds the generation and agent types" $ do
    it "round-trips Generation text hello-world with the arguments text and type" $ do
      let generation = Generation "hello-world" Nothing
          expected =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain_core", "outputs", "generation", "Generation"] :: [Text])
              , "kwargs"
                  .= object
                    [ "text" .= ("hello-world" :: Text)
                    , "type" .= ("Generation" :: Text)
                    ]
              ]
      dumpd generation `shouldBe` expected
      loadAs corePolicy (dumpd generation) `shouldBe` Right generation
    it "round-trips one agent action through the core registry" $ do
      let action =
            agentAction
              "search"
              (object ["query" .= ("haskell" :: Text)])
              "I should search"
      loadAs corePolicy (dumpd action) `shouldBe` Right action
      case dumpd action of
        Object envelope -> do
          KeyMap.lookup "id" envelope
            `shouldBe` Just (toJSON (["langchain_core", "agents", "AgentAction"] :: [Text]))
          case KeyMap.lookup "kwargs" envelope of
            Just (Object kwargs) -> do
              KeyMap.lookup "tool" kwargs `shouldBe` Just (String "search")
              KeyMap.lookup "tool_input" kwargs
                `shouldBe` Just (object ["query" .= ("haskell" :: Text)])
              KeyMap.lookup "log" kwargs `shouldBe` Just (String "I should search")
              KeyMap.lookup "type" kwargs `shouldBe` Just (String "AgentAction")
            _ -> expectationFailure "expected the constructor arguments"
        _ -> expectationFailure "expected a constructor object"
  describe "Load policy" $ do
    it "changes only the targeted field for each with function" $ do
      let registry = registryFromTypes [RegistryEntry (Proxy :: Proxy Point)]
          base = defaultPolicy registry
          secrets = Map.fromList [("OPENAI_API_KEY", "sk-test")]
          deny ident _ = Left (LCValidationFailed ident "denied")
      loadSecrets base `shouldBe` Map.empty
      loadMaxDepth base `shouldBe` 200
      loadIgnoreUnserializableFields base `shouldBe` False
      registryIds (loadRegistry base) `shouldBe` registryIds registry

      let secretPolicy = withSecrets secrets base
      loadSecrets secretPolicy `shouldBe` secrets
      registryIds (loadRegistry secretPolicy) `shouldBe` registryIds (loadRegistry base)
      loadNamespaces secretPolicy `shouldBe` loadNamespaces base
      loadMaxDepth secretPolicy `shouldBe` loadMaxDepth base
      loadIgnoreUnserializableFields secretPolicy
        `shouldBe` loadIgnoreUnserializableFields base

      let depthPolicy = withMaxDepth 7 base
      loadMaxDepth depthPolicy `shouldBe` 7
      registryIds (loadRegistry depthPolicy) `shouldBe` registryIds (loadRegistry base)
      loadNamespaces depthPolicy `shouldBe` loadNamespaces base
      loadSecrets depthPolicy `shouldBe` loadSecrets base
      loadIgnoreUnserializableFields depthPolicy
        `shouldBe` loadIgnoreUnserializableFields base

      let ignorePolicy = withIgnoreUnserializableFields True base
      loadIgnoreUnserializableFields ignorePolicy `shouldBe` True
      registryIds (loadRegistry ignorePolicy) `shouldBe` registryIds (loadRegistry base)
      loadNamespaces ignorePolicy `shouldBe` loadNamespaces base
      loadSecrets ignorePolicy `shouldBe` loadSecrets base
      loadMaxDepth ignorePolicy `shouldBe` loadMaxDepth base

      let validatorPolicy = withValidator deny base
      loadInitValidator base ["tests", "load", "Point"] Map.empty
        `shouldBe` Right ()
      loadInitValidator validatorPolicy ["tests", "load", "Point"] Map.empty
        `shouldBe` Left (LCValidationFailed ["tests", "load", "Point"] "denied")
      registryIds (loadRegistry validatorPolicy) `shouldBe` registryIds (loadRegistry base)
      loadNamespaces validatorPolicy `shouldBe` loadNamespaces base
      loadSecrets validatorPolicy `shouldBe` loadSecrets base
      loadMaxDepth validatorPolicy `shouldBe` loadMaxDepth base
      loadIgnoreUnserializableFields validatorPolicy
        `shouldBe` loadIgnoreUnserializableFields base
    it "builds the named policies from their registries with the default options" $ do
      registryIds (loadRegistry messagesPolicy)
        `shouldBe` registryIds messagesRegistry
      registryIds (loadRegistry corePolicy)
        `shouldBe` registryIds coreRegistry
      loadMaxDepth messagesPolicy `shouldBe` 200
      loadMaxDepth corePolicy `shouldBe` 200
      loadIgnoreUnserializableFields messagesPolicy `shouldBe` False
      loadIgnoreUnserializableFields corePolicy `shouldBe` False
      loadSecrets messagesPolicy `shouldBe` Map.empty
      loadSecrets corePolicy `shouldBe` Map.empty
  describe "JSON text is parsed before it is read" $ do
    it "reads valid text through the same reader as the value form" $ do
      let text =
            "{\"lc\":1,\"type\":\"constructor\",\"id\":[\"langchain\",\"schema\",\"messages\",\"AIMessage\"],\"kwargs\":{\"content\":\"hello\"}}"
      case loads messagesPolicy text of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "reports malformed text as LCJsonError" $ do
      case loads messagesPolicy "{\"lc\": 1," of
        Left (LCJsonError message) -> Text.null message `shouldBe` False
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected malformed text to be refused"
  describe "Old identifiers are translated to current ones" $ do
    it "contains 36, 5, 35 and 15 rows in the four tables and no prompt, document or output-parser row" $ do
      map
        length
        [ idMapRows serializableMapping
        , idMapRows ogSerializableMapping
        , idMapRows oldCoreNamespacesMapping
        , idMapRows jsSerializableMapping
        ]
        `shouldBe` [36, 5, 35, 15]
      let allRows =
            concatMap
              idMapRows
              [ serializableMapping
              , ogSerializableMapping
              , oldCoreNamespacesMapping
              , jsSerializableMapping
              , allMappings
              ]
          segments =
            concatMap
              (\(identifier, current) -> identifier <> current)
              allRows
          forbidden =
            [ "prompt"
            , "prompts"
            , "prompt_template"
            , "prompt_values"
            , "document"
            , "documents"
            , "output_parser"
            , "output_parsers"
            ]
      filter (`elem` segments) forbidden `shouldBe` []
    it "makes every ported type's declared identifier equal its current row in the mapping table" $ do
      let matchesCurrent identifier =
            Set.member identifier mappingCurrentIdentifiers
      Set.fromList declaredPortedIdentifiers
        `shouldBe` Set.fromList portedIdentifiers
      mapM_
        (\identifier -> matchesCurrent identifier `shouldBe` True)
        declaredPortedIdentifiers
      mapM_
        (\identifier -> resolveId allMappings identifier `shouldBe` identifier)
        declaredPortedIdentifiers
      let original = lcId (Proxy :: Proxy AIMessage)
          altered = init original <> ["AIMessageAltered"]
      original `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      altered `shouldBe` ["langchain_core", "messages", "ai", "AIMessageAltered"]
      matchesCurrent original `shouldBe` True
      matchesCurrent altered `shouldBe` False
    it "refuses langchain.prompts.prompt.PromptTemplate even with the core registry" $ do
      let identifier = ["langchain", "prompts", "prompt", "PromptTemplate"] :: [Text]
          payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= identifier
              , "kwargs" .= object ["template" .= ("Hello {name}" :: Text)]
              ]
      resolveId allMappings identifier `shouldBe` identifier
      filter
        (\(old, current) -> old == identifier || current == identifier)
        (concatMap idMapRows [serializableMapping, ogSerializableMapping, oldCoreNamespacesMapping, jsSerializableMapping])
        `shouldBe` []
      case load corePolicy payload of
        Left (LCIdentifierNotAllowed refused) -> refused `shouldBe` identifier
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the core registry to refuse the prompt template"
    it "maps langchain_core.messages.RemoveMessage to modifier.RemoveMessage and builds id msg-1" $ do
      let registry = registryFromTypes [RegistryEntry (Proxy :: Proxy RemoveMessage)]
          policy = defaultPolicy registry
          payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain_core", "messages", "RemoveMessage"] :: [Text])
              , "kwargs" .= object ["id" .= ("msg-1" :: Text)]
              ]
      case load policy payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError RemoveMessage)
            `shouldBe` Right (newRemoveMessage "msg-1")
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "maps langchain.schema.messages.AIMessage to ai.AIMessage and builds content hello" $ do
      let payload =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= (["langchain", "schema", "messages", "AIMessage"] :: [Text])
              , "kwargs" .= object ["content" .= ("hello" :: Text)]
              ]
      case load messagesPolicy payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "maps tests.load.Foo to tests.load.Foo2 with withMapping and builds Foo2 with the same arguments" $ do
      let mappings =
            withMapping
              ["tests", "load", "Foo"]
              ["tests", "load", "Foo2"]
              allMappings
          policy =
            ( defaultPolicy
                (registryFromTypes [RegistryEntry (Proxy :: Proxy Foo2)])
            )
              { loadMappings = mappings
              , loadNamespaces = Set.fromList ["tests"]
              }
          payload =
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
      case load policy payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError Foo2)
            `shouldBe` Right (Foo2 1 "hello")
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "resolves a current identifier, reverses it to its legacy ids and adds a caller row with withMapping" $ do
      let current = ["langchain_core", "messages", "modifier", "RemoveMessage"] :: [Text]
          old = ["tests", "load", "Foo"] :: [Text]
          target = ["tests", "load", "Foo2"] :: [Text]
          added = withMapping old target allMappings
      resolveId allMappings ["langchain_core", "messages", "RemoveMessage"]
        `shouldBe` current
      resolveId allMappings ["tests", "load", "Unmapped"]
        `shouldBe` ["tests", "load", "Unmapped"]
      resolveId added old `shouldBe` target
      current
        `Set.member` legacyIdsFor allMappings current
        `shouldBe` False
      ["langchain_core", "messages", "RemoveMessage"]
        `Set.member` legacyIdsFor allMappings current
        `shouldBe` True
  describe "Secrets on read come only from the caller" $ do
    it "never reads the environment and leaves a forged secret marker in user data escaped" $ do
      let forged =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("secret" :: Text)
              , "id" .= (["OPENAI_API_KEY"] :: [Text])
              ]
          escaped = object [Key.fromText lcEscapedKey .= forged]
          message = EscapingMessage "Hello" (Map.fromList [("data", forged)])
      case dumpd message of
        Object envelope ->
          case KeyMap.lookup "kwargs" envelope of
            Just (Object kwargs) ->
              case KeyMap.lookup "additional_kwargs" kwargs of
                Just (Object additional) ->
                  case KeyMap.lookup "data" additional of
                    Just field -> do
                      field `shouldBe` escaped
                      loadedToValue (loadData field) `shouldBe` Just forged
                    Nothing -> expectationFailure "expected the data argument"
                _ -> expectationFailure "expected the additional_kwargs object"
            _ -> expectationFailure "expected the constructor arguments"
        _ -> expectationFailure "expected a constructor object"
    it "resolves the OPENAI_API_KEY marker to sk-test from the secret map" $ do
      let policy =
            withSecrets
              (Map.fromList [("OPENAI_API_KEY", "sk-test")])
              (defaultPolicy emptyRegistry)
      case load policy (secretMarker "OPENAI_API_KEY") of
        Right (LoadedString value) -> value `shouldBe` "sk-test"
        Right _ -> expectationFailure "expected the secret to load as text"
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "returns null for OPENAI_API_KEY from an empty map even when the environment holds it" $ do
      case load (defaultPolicy emptyRegistry) (secretMarker "OPENAI_API_KEY") of
        Right LoadedNull -> pure ()
        Right _ -> expectationFailure "expected a missing secret to load as null"
        Left err -> expectationFailure ("unexpected load error: " <> show err)
  describe "A not implemented object fails unless ignored" $ do
    let notImplemented =
          object
            [ "lc" .= (1 :: Int)
            , "type" .= ("not_implemented" :: Text)
            , "id" .= (["tests", "load", "Opaque"] :: [Text])
            , "repr" .= ("Opaque(42)" :: Text)
            ]
        payload =
          object
            [ "lc" .= (1 :: Int)
            , "type" .= ("constructor" :: Text)
            , "id"
                .= (["langchain", "schema", "messages", "AIMessage"] :: [Text])
            , "kwargs"
                .= object
                  [ "content" .= ("hello" :: Text)
                  , "extra" .= notImplemented
                  ]
            ]
    it "refuses a not_implemented field with an error naming its identifier" $ do
      case load messagesPolicy payload of
        Left (LCNotImplemented refused repr) -> do
          refused `shouldBe` ["tests", "load", "Opaque"]
          repr `shouldBe` Just "Opaque(42)"
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the not implemented field to be refused"
    it "turns the same field into null and builds the message with the ignore option" $ do
      case load (withIgnoreUnserializableFields True messagesPolicy) payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "turns a root not_implemented object into null when ignored" $ do
      case load (withIgnoreUnserializableFields True (defaultPolicy emptyRegistry)) notImplemented of
        Right LoadedNull -> pure ()
        Right _ -> expectationFailure "expected the ignored object to load as null"
        Left err -> expectationFailure ("unexpected load error: " <> show err)
  describe "Nesting is limited to 200 levels" $ do
    it "refuses a dictionary and a list nested 500 levels with LCTooDeep 200" $ do
      expectTooDeep 200 (load (defaultPolicy emptyRegistry) (nestedDictionary 500))
      expectTooDeep 200 (load (defaultPolicy emptyRegistry) (nestedList 500))
    it "returns a dictionary and a list nested exactly 200 levels unchanged" $ do
      let policy = defaultPolicy emptyRegistry
          dictionary = nestedDictionary 200
          list = nestedList 200
      fmap loadedToValue (load policy dictionary) `shouldBe` Right (Just dictionary)
      fmap loadedToValue (load policy list) `shouldBe` Right (Just list)
    it "uses a caller-lowered max depth and leaves the default at 200" $ do
      let lowered = withMaxDepth 3 (defaultPolicy emptyRegistry)
      loadMaxDepth (defaultPolicy emptyRegistry) `shouldBe` 200
      fmap loadedToValue (load lowered (nestedDictionary 3))
        `shouldBe` Right (Just (nestedDictionary 3))
      fmap loadedToValue (load lowered (nestedList 3))
        `shouldBe` Right (Just (nestedList 3))
      expectTooDeep 3 (load lowered (nestedDictionary 4))
      expectTooDeep 3 (load lowered (nestedList 4))

  describe "Constructor arguments are validated before construction" $ do
    let messagePayload format =
          object
            [ "lc" .= (1 :: Int)
            , "type" .= ("constructor" :: Text)
            , "id"
                .= (["langchain", "schema", "messages", "AIMessage"] :: [Text])
            , "kwargs"
                .= object
                  [ "content" .= ("Hello" :: Text)
                  , "template_format" .= (format :: Text)
                  ]
            ]
        expectedId = ["langchain", "schema", "messages", "AIMessage"] :: [Text]
    it "calls the validator once with langchain.schema.messages.AIMessage and content Hello" $ do
      let checking identifier kwargs
            | identifier /= expectedId =
                Left (LCValidationFailed identifier "unexpected identifier")
            | otherwise = case Map.lookup "content" kwargs of
                Just (LoadedString "Hello") -> Right ()
                _ -> Left (LCValidationFailed identifier "unexpected arguments")
          policy = withValidator checking messagesPolicy
      case load policy (messagePayload "f-string") of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "Hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "refuses template_format jinja2 with the Jinja2 error while building f-string" $ do
      case load messagesPolicy (messagePayload "jinja2") of
        Left (LCValidationFailed identifier message) -> do
          identifier `shouldBe` expectedId
          ("Jinja2 templates are not allowed" `Text.isInfixOf` message)
            `shouldBe` True
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the default validator to refuse jinja2"
      case load messagesPolicy (messagePayload "f-string") of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "Hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "prevents construction when the validator returns an error" $ do
      let deny identifier _ = Left (LCValidationFailed identifier "blocked")
          policy = withValidator deny messagesPolicy
          payload = messagePayload "f-string"
      case load policy payload of
        Left (LCValidationFailed identifier message) -> do
          identifier `shouldBe` expectedId
          message `shouldBe` "blocked"
        Left err -> expectationFailure ("unexpected load error: " <> show err)
        Right _ -> expectationFailure "expected the validator to prevent construction"
      case load messagesPolicy payload of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "Hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "passes the mapping key, not the resolved identifier, to the validator" $ do
      let checking identifier _ =
            if identifier == expectedId
              then Right ()
              else Left (LCValidationFailed identifier "unexpected identifier")
          policy = withValidator checking messagesPolicy
      case load policy (messagePayload "f-string") of
        Right loaded ->
          (fromLoaded loaded :: Either LoadError AIMessage)
            `shouldBe` Right (aiMessage (TextContent "Hello"))
        Left err -> expectationFailure ("unexpected load error: " <> show err)
    it "exposes the default validator and refuses only jinja2 directly" $ do
      defaultInitValidator expectedId Map.empty `shouldBe` Right ()
      defaultInitValidator
        expectedId
        (Map.fromList [("template_format", LoadedString "f-string")])
        `shouldBe` Right ()
      let jinja2 =
            Map.fromList [("template_format", LoadedString "jinja2")]
      case defaultInitValidator expectedId jinja2 of
        Left (LCValidationFailed identifier message) -> do
          identifier `shouldBe` expectedId
          ("Jinja2 templates are not allowed" `Text.isInfixOf` message)
            `shouldBe` True
        Left err -> expectationFailure ("unexpected validation error: " <> show err)
        Right _ -> expectationFailure "expected the default validator to refuse jinja2"
  describe "A Haskell type declares how it is written and read" $ do
    it "reports the wrong typed downcast as LCNotSerializable and recovers the right LoadedSerializable" $ do
      let loaded = LoadedSerializable (ConstructorFoo 1 "hello")
      (fromLoaded loaded :: Either LoadError ConstructorFoo)
        `shouldBe` Right (ConstructorFoo 1 "hello")
      case (fromLoaded loaded :: Either LoadError Fields) of
        Left (LCNotSerializable ident) ->
          ident `shouldBe` ["tests", "load", "Fields"]
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the downcast of another type to fail"
      case (fromLoaded (LoadedString "plain") :: Either LoadError ConstructorFoo) of
        Left (LCNotSerializable ident) ->
          ident `shouldBe` ["tests", "load", "Foo"]
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right _ -> expectationFailure "expected the downcast of plain data to fail"
    it "round-trips Point x 1 y 2 through its declaration as my.app.Point" $ do
      let registry = registryFromTypes [RegistryEntry (Proxy :: Proxy Point)]
          policy =
            (defaultPolicy registry)
              {loadNamespaces = Set.fromList ["my"]}
          expected =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id" .= (["my", "app", "Point"] :: [Text])
              , "kwargs" .= object ["x" .= (1 :: Int), "y" .= (2 :: Int)]
              ]
      dumpd (Point 1 2) `shouldBe` expected
      loadAs policy (dumpd (Point 1 2)) `shouldBe` Right (Point 1 2)
      case dumps defaultDumpsOptions (Point 1 2) of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> loadsAs policy text `shouldBe` Right (Point 1 2)
    it "refuses Point with LCIdentifierNotAllowed when the registry omits Point" $ do
      let policy =
            defaultPolicy
              (registryFromTypes [RegistryEntry (Proxy :: Proxy ConstructorFoo)])
          refused = Left (LCIdentifierNotAllowed ["my", "app", "Point"]) :: Either LoadError Point
      loadAs policy (dumpd (Point 1 2)) `shouldBe` refused
      case dumps defaultDumpsOptions (Point 1 2) of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> loadsAs policy text `shouldBe` refused
  describe "A nested value round-trips through its registry" $ do
    it "serializes a plain dictionary holding a serializable object and a list of plain dictionaries and reads it back without leaking an escape wrapper" $ do
      let firstItem =
            object
              [ "name" .= ("first" :: Text)
              , "value" .= (1 :: Int)
              ]
          secondItem =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("user-data" :: Text)
              , "id" .= (["keep", "me"] :: [Text])
              ]
          nested = NestedPayload (Point 1 2) [firstItem, secondItem]
          written = dumpd nested
          registry =
            registryFromTypes
              [ RegistryEntry (Proxy :: Proxy NestedPayload)
              , RegistryEntry (Proxy :: Proxy Point)
              ]
          policy =
            (defaultPolicy registry)
              { loadNamespaces = Set.fromList ["tests", "my"]
              }
      containsEscapedKey written `shouldBe` True
      loadAs policy written `shouldBe` Right nested
      case dumps defaultDumpsOptions nested of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> loadsAs policy text `shouldBe` Right nested
      case load policy written of
        Right loaded -> do
          (fromLoaded loaded :: Either LoadError NestedPayload)
            `shouldBe` Right nested
          case (fromLoaded loaded :: Either LoadError NestedPayload) of
            Right decoded ->
              map containsEscapedKey (nestedPayloadItems decoded)
                `shouldBe` [False, False]
            Left err -> expectationFailure ("unexpected decode error: " <> show err)
        Left err -> expectationFailure ("unexpected load error: " <> show err)
  describe "The umbrella module re-exports the public names" $ do
    it "writes and reads through LangChain.Core.Load" $ do
      let value = object ["a" .= (1 :: Int)]
          policy =
            (LC.defaultPolicy (LC.registryFromTypes [LC.RegistryEntry (Proxy :: Proxy Point)]))
              { LC.loadNamespaces = Set.fromList ["my"]
              }
      LC.dumpd value `shouldBe` value
      fmap loadedToValue (LC.load policy (LC.dumpd value))
        `shouldBe` Right (Just value)
      case LC.dumps LC.defaultDumpsOptions (Point 1 2) of
        Left err -> expectationFailure ("unexpected dump error: " <> show err)
        Right text -> LC.loadsAs policy text `shouldBe` Right (Point 1 2)
      LC.serializedToValue (LC.toSerialized (Point 1 2))
        `shouldBe` serializedToValue (toSerialized (Point 1 2))
      (LC.fromLoaded (LoadedSerializable (Point 1 2)) :: Either LoadError Point)
        `shouldBe` Right (Point 1 2)
      loadedToValue (LC.loadData value)
        `shouldBe` Just value
      LC.defaultInitValidator ["my", "app", "Point"] Map.empty `shouldBe` Right ()
      LC.resolveId LC.allMappings ["langchain_core", "messages", "ai", "AIMessage"]
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      LC.resolveId LC.serializableMapping ["langchain", "schema", "messages", "AIMessage"]
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      LC.resolveId LC.ogSerializableMapping ["langchain", "schema", "AIMessage"]
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      LC.resolveId LC.oldCoreNamespacesMapping ["langchain_core", "messages", "ai", "AIMessage"]
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      LC.resolveId LC.jsSerializableMapping ["langchain_core", "messages", "AIMessage"]
        `shouldBe` ["langchain_core", "messages", "ai", "AIMessage"]
      ["langchain", "schema", "messages", "AIMessage"]
        `Set.member` LC.legacyIdsFor LC.allMappings ["langchain_core", "messages", "ai", "AIMessage"]
        `shouldBe` True
      let withRow =
            LC.withMapping
              ["tests", "load", "Old"]
              ["tests", "load", "New"]
              LC.allMappings
      LC.resolveId withRow ["tests", "load", "Old"]
        `shouldBe` ["tests", "load", "New"]
      let forged = object ["lc" .= (1 :: Int)]
      LC.unescapeValue (LC.escapeValue forged) `shouldBe` forged
      escapeValue (escapeValue forged) `shouldBe` escapeValue forged
      LC.needsEscaping (KeyMap.singleton (Key.fromText "lc") (Number 1))
        `shouldBe` True
      LC.isEscapedWrapper
        (KeyMap.singleton (Key.fromText LC.lcEscapedKey) (Object KeyMap.empty))
        `shouldBe` True
