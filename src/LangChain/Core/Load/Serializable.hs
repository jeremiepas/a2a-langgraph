-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE GADTs #-}
-- | The serializable declaration, its value tree and the loaded value tree.
--
-- This module is the small part of the LangChain serialization format that a
-- ported type declares: its Python identifier, the constructor arguments it
-- writes, and the decoder that reads them back. The writer turns a
-- 'Serialized' value into the @lc=1@ JSON envelope; the reader builds a
-- 'Loaded' tree and asks the type to decode it.
module LangChain.Core.Load.Serializable
  ( LCId
  , LCValue (..)
  , LCFields (..)
  , SomeSerializable (..)
  , Loaded (..)
  , LoadError (..)
  , LCSerializable (..)
  , Serialized (..)
  , lcNamespace
  , toSerialized
  , fromLoaded
  , serializedToValue
  , loadedToValue
  , loadedObjectValue
  , valueToLoaded
  , lcFieldsFromEnvelope
  , lcFieldsFromValue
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

-- | The identifier of a serializable type, one text per namespace segment.
type LCId = [Text]

-- | A constructor argument value in the serialization format.
--
-- The writer keeps the distinction between plain JSON data (@'LCPlain'@),
-- another serializable object (@'LCNested'@), a list, a map and a secret
-- marker, so the escape rule can protect user data without protecting the
-- objects it just wrote.
data LCValue
  = LCPlain !Value
  -- ^ Plain JSON data, escaped recursively by the writer.
  | LCNested !SomeSerializable
  -- ^ Another serializable object, written as its own constructor.
  | LCList ![LCValue]
  -- ^ A list of serialization values.
  | LCMap !(Map Text LCValue)
  -- ^ A map of serialization values.
  | LCSecret !LCId
  -- ^ A secret marker, replaced after the constructor arguments are built.

-- | The constructor arguments of a serializable object.
newtype LCFields = LCFields
  { lcFieldsMap :: Map Text LCValue
  -- ^ The arguments keyed by their Python keyword name.
  }

-- | A serializable value of an unknown concrete type.
data SomeSerializable where
  SomeSerializable :: LCSerializable a => a -> SomeSerializable

-- | A revived value tree.
--
-- A plain node keeps user dictionaries as 'LoadedObject'; a serializable node
-- keeps the typed value behind the 'Typeable' constraint, so 'fromLoaded' can
-- recover it without forcing the whole payload into one type.
data Loaded
  = LoadedNull
  -- ^ A JSON null.
  | LoadedBool !Bool
  -- ^ A JSON boolean.
  | LoadedNumber !Scientific
  -- ^ A JSON number.
  | LoadedString !Text
  -- ^ A JSON string.
  | LoadedArray ![Loaded]
  -- ^ A JSON array.
  | LoadedObject !(Map Text Loaded)
  -- ^ A plain JSON object.
  | forall a. LCSerializable a => LoadedSerializable a
  -- ^ A serializable object that the registry allowed.

-- | A failure of the serialization reader or of a type decoder.
data LoadError
  = LCIdentifierNotAllowed !LCId
  -- ^ The identifier is not in the registry.
  | LCInvalidNamespace !LCId
  -- ^ The identifier is outside the allowed namespaces.
  | LCNotImplemented !LCId !(Maybe Text)
  -- ^ The payload is a @not_implemented@ marker.
  | LCNotSerializable !LCId
  -- ^ The identifier does not belong to the expected type.
  | LCTooDeep !Int
  -- ^ The payload is deeper than the policy allows.
  | LCInvalidShape !Text
  -- ^ The payload has a shape the reader cannot use.
  | LCValidationFailed !LCId !Text
  -- ^ The pre-construction validator refused the arguments.
  | LCJsonError !Text
  -- ^ The text is not valid JSON.
  deriving stock (Eq, Show)

-- | A type that declares how it appears in the LangChain JSON envelope.
class Typeable a => LCSerializable a where
  -- | The Python identifier of the type.
  lcId :: Proxy a -> LCId
  -- | Whether the type is written as a constructor.
  lcIsSerializable :: Proxy a -> Bool
  lcIsSerializable _ = False
  -- | The secret fields of the value, keyed by their argument path.
  lcSecrets :: a -> Map Text Text
  lcSecrets _ = Map.empty
  -- | Extra arguments merged after the declared fields.
  lcAttributes :: a -> LCFields
  lcAttributes _ = LCFields Map.empty
  -- | The constructor arguments the type writes.
  lcToKwargs :: a -> LCFields
  lcToKwargs _ = LCFields Map.empty
  -- | Read the constructor arguments back into a value.
  lcFromKwargs :: Map Text Loaded -> Either LoadError a
  lcFromKwargs _ = Left (LCInvalidShape "lcFromKwargs is not implemented")
  -- | The best-effort representation of a non-serializable value.
  lcRepr :: a -> Maybe Text
  lcRepr _ = Nothing

-- | The namespace of a serializable type, its identifier without the type name.
lcNamespace :: LCSerializable a => Proxy a -> [Text]
lcNamespace proxy =
  case reverse (lcId proxy) of
    [] -> []
    _ : rest -> reverse rest

-- | A serialized object before it is turned into JSON.
data Serialized
  = SerializedConstructor !LCId !(Map Text LCValue)
  -- ^ A constructor with its identifier and arguments.
  | SerializedSecret !LCId
  -- ^ A secret marker with the secret identifier.
  | SerializedNotImplemented !LCId !(Maybe Text)
  -- ^ A non-serializable value and its best-effort representation.

-- | Write a value in the serialized form.
--
-- A type that opts out produces a @not_implemented@ object. A serializable
-- type produces a constructor whose arguments are its fields, its attributes
-- merged after them, and its secret fields replaced by secret markers.
toSerialized :: forall a. LCSerializable a => a -> Serialized
toSerialized value
  | not (lcIsSerializable (Proxy @a)) =
      SerializedNotImplemented (lcId (Proxy @a)) (lcRepr value)
  | otherwise =
      let fields = lcToKwargs value
          attributes = lcAttributes value
          merged = Map.union (lcFieldsMap attributes) (lcFieldsMap fields)
       in SerializedConstructor
            (lcId (Proxy @a))
            (applySecrets (lcSecrets value) merged)

-- | Replace the secret fields named by the secret map with secret markers.
applySecrets :: Map Text Text -> Map Text LCValue -> Map Text LCValue
applySecrets secrets fields =
  foldr replace fields (Map.toList secrets)
  where
    replace (path, secretId) current = case Text.splitOn "." path of
      [key] -> Map.insert key (LCSecret [secretId]) current
      _ -> current

-- | Recover a typed value from a revived tree.
fromLoaded :: forall a. LCSerializable a => Loaded -> Either LoadError a
fromLoaded (LoadedSerializable value) =
  case cast value of
    Just typed -> Right typed
    Nothing -> Left (LCNotSerializable (lcId (Proxy @a)))
fromLoaded _ =
  Left (LCInvalidShape "fromLoaded: the value is not a serializable object")

-- | Write a serialized object as its @lc=1@ JSON envelope.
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

-- | Write a map of serialization values as a JSON object.
lcValueObject :: Map Text LCValue -> Value
lcValueObject values =
  Object
    ( KeyMap.fromList
        [(Key.fromText key, lcValueToValue value) | (key, value) <- Map.toList values]
    )

-- | Write one serialization value as JSON.
lcValueToValue :: LCValue -> Value
lcValueToValue value = case value of
  LCPlain plainValue -> escapeValue plainValue
  LCNested (SomeSerializable nested) -> serializedToValue (toSerialized nested)
  LCList values -> toJSON (map lcValueToValue values)
  LCMap values -> lcValueObject values
  LCSecret identifier -> serializedToValue (SerializedSecret identifier)

-- | Write a revived tree back as JSON without reviving it again.
loadedToValue :: Loaded -> Value
loadedToValue value = case value of
  LoadedNull -> Null
  LoadedBool boolValue -> Bool boolValue
  LoadedNumber numberValue -> Number numberValue
  LoadedString textValue -> String textValue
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

-- | Write the arguments of a constructor as a JSON object.
loadedObjectValue :: Map Text Loaded -> Value
loadedObjectValue values =
  Object
    ( KeyMap.fromList
        [(Key.fromText key, loadedToValue child) | (key, child) <- Map.toList values]
    )

-- | Read a JSON value as a plain revived tree, without running the reader.
valueToLoaded :: Value -> Loaded
valueToLoaded value = case value of
  Null -> LoadedNull
  Bool boolValue -> LoadedBool boolValue
  Number numberValue -> LoadedNumber numberValue
  String textValue -> LoadedString textValue
  Array values -> LoadedArray (map valueToLoaded (foldr (:) [] values))
  Object values ->
    LoadedObject
      ( Map.fromList
          [(Key.toText key, valueToLoaded child) | (key, child) <- KeyMap.toList values]
      )

-- | Read the @data@ object of an envelope, or a bare data object, as fields.
lcFieldsFromEnvelope :: Value -> LCFields
lcFieldsFromEnvelope (Object envelope) =
  case KeyMap.lookup "data" envelope of
    Just dataValue@(Object _) -> lcFieldsFromValue dataValue
    _ -> lcFieldsFromValue (Object envelope)
lcFieldsFromEnvelope _ = LCFields Map.empty

-- | Read a JSON object as plain serialization fields.
lcFieldsFromValue :: Value -> LCFields
lcFieldsFromValue (Object objectValue) =
  LCFields
    ( Map.fromList
        [(Key.toText key, LCPlain child) | (key, child) <- KeyMap.toList objectValue]
    )
lcFieldsFromValue _ = LCFields Map.empty
