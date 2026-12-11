-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The serializable declaration: the JSON envelope of a LangChain object and
-- how a type states what it writes and how it is read back.
module LangChain.Core.Load.Serializable
  ( LCId
  , LCValue (..)
  , LCFields (..)
  , LCField (..)
  , SomeSerializable (..)
  , Serialized (..)
  , Loaded (..)
  , LoadError (..)
  , LCSerializable (..)
  , lcNamespace
  , objectFields
  , toSerialized
  , serializedToValue
  , fromLoaded
  , loadedObjectValue
  , lcFieldsFromEnvelope
  ) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable, cast)
import LangChain.Core.Load.Validation (escapeValue)

-- | The identifier of a serialized object: the namespace segments followed by
-- the type name, as the Python @lc_id@ returns it.
type LCId = [Text]

-- | A constructor-argument value.
--
-- A plain JSON value is escaped recursively when it is written; a nested
-- serializable value is written as its own constructor; a list and a map
-- recurse into their elements.
data LCValue
  = -- | A plain JSON value, escaped recursively when written.
    LCPlain !Value
  | -- | Another serializable object.
    LCNested !SomeSerializable
  | -- | A list of constructor-argument values.
    LCList ![LCValue]
  | -- | A map of constructor-argument values.
    LCMap !(Map Text LCValue)

-- | The constructor arguments of a serialized object, keyed by argument name.
newtype LCFields = LCFields
  { -- | The constructor arguments the wrapper holds.
    unLCFields :: Map Text LCValue
  }

-- | One constructor argument the writer may include.
data LCField = LCField
  { -- | The constructor argument name.
    lcFieldName :: !Text
  , -- | Whether the field is required, and therefore always written.
    lcFieldRequired :: !Bool
  , -- | The declared default, compared with the value for an optional field.
    lcFieldDefault :: !(Maybe Value)
  , -- | The value written when the field is useful.
    lcFieldValue :: !LCValue
  }

-- | A serializable value whose concrete type is hidden behind the declaration.
data SomeSerializable
  = -- | Hide a serializable value behind its declaration.
    forall a. LCSerializable a => SomeSerializable a

-- | The JSON envelope a value writes, one constructor per kind of object.
data Serialized
  = -- | An object that opted into serialization.
    SerializedConstructor
      { -- | The identifier of the object.
        serializedId :: !LCId
      , -- | The constructor arguments of the object.
        serializedKwargs :: !LCFields
      }
  | -- | A secret marker, which carries only the secret id.
    SerializedSecret
      { -- | The identifier that holds the secret id.
        serializedId :: !LCId
      }
  | -- | An object that did not opt into serialization.
    SerializedNotImplemented
      { -- | The identifier of the object.
        serializedId :: !LCId
      , -- | The best-effort representation of the object, or 'Nothing'.
        serializedRepr :: !(Maybe Text)
      }

-- | A value produced by the reader, with each serializable object kept at its
-- declared type.
data Loaded
  = -- | A JSON null.
    LoadedNull
  | -- | A JSON boolean.
    LoadedBool !Bool
  | -- | A JSON number.
    LoadedNumber !Scientific
  | -- | A JSON string.
    LoadedString !Text
  | -- | A JSON array.
    LoadedArray ![Loaded]
  | -- | A JSON object that is not a serializable constructor.
    LoadedObject !(Map Text Loaded)
  | -- | A serializable object built from its declaration.
    forall a. LCSerializable a => LoadedSerializable a

-- | The reasons the reader and the declaration can refuse a value.
data LoadError
  = -- | The identifier is not in the caller's allowed list.
    LCIdentifierNotAllowed !LCId
  | -- | The identifier's first segment is not an allowed namespace.
    LCInvalidNamespace !LCId
  | -- | A @not_implemented@ object was met and could not be ignored.
    LCNotImplemented !LCId !(Maybe Text)
  | -- | The type does not implement the decoder for the requested value.
    LCNotSerializable !LCId
  | -- | The value is nested deeper than the configured limit.
    LCTooDeep !Int
  | -- | The JSON value does not have the shape the operation expects.
    LCInvalidShape !Text
  | -- | The caller's validator refused the constructor arguments.
    LCValidationFailed !LCId !Text
  | -- | The JSON text could not be parsed.
    LCJsonError !Text
  deriving stock (Eq, Show)

-- | The declaration by which a Haskell type takes part in LangChain
-- serialization: its identifier, secret map, extra attributes, constructor
-- arguments, decoder and best-effort representation.
--
-- The defaults make a type that opts out implement only 'lcId'; every other
-- method is empty, and 'toSerialized' then writes the @not_implemented@ form.
class Typeable a => LCSerializable a where
  -- | The wire identifier of the type: its namespace followed by its name.
  lcId :: Proxy a -> LCId

  -- | Whether the type opts into serialization. Defaults to 'False'.
  lcIsSerializable :: Proxy a -> Bool
  lcIsSerializable _ = False

  -- | The constructor argument names that hold secrets, mapped to secret ids.
  lcSecrets :: a -> Map Text Text
  lcSecrets _ = Map.empty

  -- | Extra attributes merged into the constructor arguments after the fields.
  lcAttributes :: a -> LCFields
  lcAttributes _ = LCFields Map.empty

  -- | The constructor arguments the type writes.
  lcToKwargs :: a -> LCFields
  lcToKwargs _ = LCFields Map.empty

  -- | Build the type from constructor arguments. The default refuses them.
  lcFromKwargs :: Map Text Loaded -> Either LoadError a
  lcFromKwargs _ = Left (LCNotSerializable (lcId (Proxy @a)))

  -- | The best-effort representation written by the @not_implemented@ form.
  lcRepr :: a -> Maybe Text
  lcRepr _ = Nothing

-- | The namespace of a type: its identifier without the final type name.
lcNamespace :: LCSerializable a => Proxy a -> [Text]
lcNamespace = init . lcId

-- | Recover a value of the requested type from a loaded value.
--
-- A 'LoadedSerializable' that holds the requested type is returned unchanged.
-- Any other value, whether a serializable object of a different type or plain
-- data, is refused with 'LCNotSerializable' naming the requested type. A
-- target type that does not implement 'LCSerializable' is a type error at
-- compile time.
fromLoaded :: forall a. LCSerializable a => Loaded -> Either LoadError a
fromLoaded = \case
  LoadedSerializable value ->
    maybe (Left notSerializable) Right (cast value)
  _ -> Left notSerializable
  where
    notSerializable = LCNotSerializable (lcId (Proxy @a))

-- | The constructor arguments of an object from its declared fields.
--
-- A required field is always written. An optional field is written only when
-- its value is truthy or differs from its declared default, following
-- @_is_field_useful@. A value that cannot be compared with JSON is treated as
-- different, so it is written.
objectFields :: [LCField] -> LCFields
objectFields fields =
  LCFields
    ( Map.fromList
        [ (lcFieldName field, lcFieldValue field)
        | field <- fields
        , isFieldUseful field
        ]
    )

-- | Whether a field is written: required always, optional when truthy or not
-- its declared default.
isFieldUseful :: LCField -> Bool
isFieldUseful field
  | lcFieldRequired field = True
  | lcValueTruthy (lcFieldValue field) = True
  | otherwise =
      maybe
        (lcValueDiffersFrom Null (lcFieldValue field))
        (\declared -> lcValueDiffersFrom declared (lcFieldValue field))
        (lcFieldDefault field)

-- | Python truthiness for a constructor-argument value.
lcValueTruthy :: LCValue -> Bool
lcValueTruthy = \case
  LCPlain value -> valueTruthy value
  LCNested _ -> True
  LCList values -> not (null values)
  LCMap values -> not (Map.null values)

-- | Python truthiness for a JSON value.
valueTruthy :: Value -> Bool
valueTruthy = \case
  Null -> False
  Bool value -> value
  Number value -> value /= 0
  String value -> not (Text.null value)
  Array values -> not (null values)
  Object values -> not (KeyMap.null values)

-- | Whether a constructor-argument value differs from a JSON default.
lcValueDiffersFrom :: Value -> LCValue -> Bool
lcValueDiffersFrom declared value =
  case lcValueAsJson value of
    Just json -> json /= declared
    Nothing -> True

-- | The JSON form of a constructor-argument value, when it can be compared
-- with a declared default. A nested serializable object cannot be compared.
lcValueAsJson :: LCValue -> Maybe Value
lcValueAsJson = \case
  LCPlain value -> Just value
  LCNested _ -> Nothing
  LCList values -> toJSON <$> traverse lcValueAsJson values
  LCMap values -> toJSON <$> traverse lcValueAsJson values

-- | Merge the declared attributes after the fields, so an attribute overrides
-- a field of the same name.
mergeAttributes :: LCFields -> LCFields -> LCFields
mergeAttributes fields attributes =
  LCFields (Map.union (unLCFields attributes) (unLCFields fields))

-- | The secret marker written in place of a secret value, carrying the secret
-- id as its identifier.
secretMarker :: Text -> LCValue
secretMarker secretId =
  LCMap
    ( Map.fromList
        [ ("lc", LCPlain (Number 1))
        , ("type", LCPlain (String "secret"))
        , ("id", LCList [LCPlain (String secretId)])
        ]
    )

-- | Replace every declared secret field's value with its secret marker.
--
-- A field named in the secret map is written even when it would otherwise be
-- omitted, following the Python @to_json@, which includes every secret.
replaceSecrets :: Map Text Text -> LCFields -> LCFields
replaceSecrets secrets (LCFields kwargs) =
  LCFields (Map.union (Map.map secretMarker secrets) kwargs)

-- | Write a value as its LangChain JSON envelope.
--
-- A type that opts in becomes a constructor with its identifier and
-- constructor arguments; a type that opts out becomes the @not_implemented@
-- form with its identifier and representation.
toSerialized :: forall a. LCSerializable a => a -> Serialized
toSerialized value
  | lcIsSerializable (Proxy @a) =
      SerializedConstructor
        { serializedId = lcId (Proxy @a)
        , serializedKwargs =
            replaceSecrets
              (lcSecrets value)
              (mergeAttributes (lcToKwargs value) (lcAttributes value))
        }
  | otherwise =
      SerializedNotImplemented
        { serializedId = lcId (Proxy @a)
        , serializedRepr = lcRepr value
        }

-- | Write a serialized value as its @lc=1@ JSON envelope.
--
-- A constructor carries its identifier and constructor arguments; a secret
-- carries only its identifier; an object that does not opt in carries its
-- identifier and the type's best-effort representation, or @null@ when the
-- type gives none.
serializedToValue :: Serialized -> Value
serializedToValue serialized = case serialized of
  SerializedConstructor identifier kwargs ->
    object
      [ "lc" .= (1 :: Int)
      , "type" .= ("constructor" :: Text)
      , "id" .= identifier
      , "kwargs" .= lcValueObject kwargs
      ]
  SerializedSecret identifier ->
    object
      [ "lc" .= (1 :: Int)
      , "type" .= ("secret" :: Text)
      , "id" .= identifier
      ]
  SerializedNotImplemented identifier reprText ->
    object
      [ "lc" .= (1 :: Int)
      , "type" .= ("not_implemented" :: Text)
      , "id" .= identifier
      , "repr" .= reprText
      ]

-- | Write constructor arguments as a JSON object.
lcValueObject :: LCFields -> Value
lcValueObject (LCFields values) =
  Object
    ( KeyMap.fromList
        [ (Key.fromText key, lcValueToValue value)
        | (key, value) <- Map.toList values
        ]
    )

-- | Write one constructor-argument value as JSON.
--
-- A plain value has its user dictionaries escaped; a nested serializable value
-- is written as its own constructor; a list and a map recurse into their
-- elements.
lcValueToValue :: LCValue -> Value
lcValueToValue = \case
  LCPlain value -> escapeValue value
  LCNested (SomeSerializable nested) -> serializedToValue (toSerialized nested)
  LCList values -> toJSON (map lcValueToValue values)
  LCMap values -> lcValueObject (LCFields values)

-- | Write loaded constructor arguments as a JSON object.
--
-- The message declarations build their JSON form and hand it to
-- 'lcFieldsFromEnvelope'; the reader hands the loaded arguments back to the
-- same declarations, which convert them with this function before decoding.
loadedObjectValue :: Map.Map Text Loaded -> Value
loadedObjectValue values =
  Object
    ( KeyMap.fromList
        [ (Key.fromText key, loadedToValue child)
        | (key, child) <- Map.toList values
        ]
    )

-- | Write a loaded value back as JSON without building its serializable
-- objects again.
loadedToValue :: Loaded -> Value
loadedToValue = \case
  LoadedNull -> Null
  LoadedBool value -> Bool value
  LoadedNumber value -> Number value
  LoadedString value -> String value
  LoadedArray values -> toJSON (map loadedToValue values)
  LoadedObject values ->
    Object
      ( KeyMap.fromList
          [ (Key.fromText key, loadedToValue child)
          | (key, child) <- Map.toList values
          ]
      )
  LoadedSerializable serializable ->
    serializedToValue (toSerialized serializable)

-- | Read the @data@ object of a message envelope, or a bare data object, as
-- constructor arguments.
--
-- A message type's own JSON form is often an envelope with a @data@ object;
-- the serialization form wants the constructor arguments themselves, so the
-- @data@ object is unwrapped when it is present and the whole object is used
-- otherwise.
lcFieldsFromEnvelope :: Value -> LCFields
lcFieldsFromEnvelope (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just dataValue@(Object _) -> lcFieldsFromValue dataValue
    _ -> lcFieldsFromValue (Object envelope)
lcFieldsFromEnvelope _ = LCFields Map.empty

-- | Read a JSON object as plain constructor arguments.
lcFieldsFromValue :: Value -> LCFields
lcFieldsFromValue (Object objectValue) =
  LCFields
    ( Map.fromList
        [ (Key.toText key, LCPlain child)
        | (key, child) <- KeyMap.toList objectValue
        ]
    )
lcFieldsFromValue _ = LCFields Map.empty
