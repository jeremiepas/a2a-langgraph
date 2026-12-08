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
  , SomeSerializable (..)
  , Serialized (..)
  , Loaded (..)
  , LoadError (..)
  , LCSerializable (..)
  , lcNamespace
  , toSerialized
  ) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Typeable (Typeable)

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
        , serializedKwargs = lcToKwargs value
        }
  | otherwise =
      SerializedNotImplemented
        { serializedId = lcId (Proxy @a)
        , serializedRepr = lcRepr value
        }
