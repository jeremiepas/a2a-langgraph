-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The typed serialization contract used by the checkpoint types.
--
-- A value is written as a type tag and a payload, and is read back only for
-- the type the caller requests. This module is the checkpoint package's
-- serializer core; the richer serializer, encryption, event hooks and cache
-- layers extend it. Every value written by 'dumpsTyped' reads back through
-- 'loadsTyped' at the same type.
--
-- The tag is a stable text name such as @int@ or @str@; the reserved @null@
-- carries an absent value and @bytes@ a 'ByteString'. A caller-declared type
-- uses a qualified name such as @my.app.Point@, and an encrypted value adds the
-- cipher suffix @+aes@ to its inner tag. A read succeeds only when the
-- requested type's tag matches the value and the tag is in
-- 'serdeAllowedTags'. 'defaultSerdeConfig' always accepts the built-in safe
-- tags, and 'withAllowedTags' adds a graph's own tags.
module LangGraph.Checkpoint.Serde.Base
  ( TypeTag (..)
  , TypedValue (..)
  , SerdeError (..)
  , SerdeConfig (..)
  , SerdeType (..)
  , SerdeEventKind (..)
  , SerdeEvent (..)
  , defaultSerdeConfig
  , withAllowedTags
  , dumpsTyped
  , loadsTyped
  , loadsTypedWithEvents
  , typeBlockedEvent
  , typeUnregisteredEvent
  , methodBlockedEvent
  , encodeField
  , decodeFields
  ) where

import Codec.CBOR.Decoding (Decoder, decodeBool, decodeBytes, decodeDouble, decodeInt, decodeString)
import Codec.CBOR.Encoding (Encoding, encodeBool, encodeBytes, encodeDouble, encodeInt, encodeString)
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Write (toStrictByteString)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Text.Read (readMaybe)

-- | The stable identifier of a serialized type.
--
-- A built-in tag is a bare name such as @int@ or @bytes@; a caller-declared
-- type uses a qualified name such as @my.app.Point@. An encrypted value adds
-- the cipher suffix @+aes@ to the tag of its inner value.
newtype TypeTag = TypeTag
  { -- | The text written alongside the payload.
    unTypeTag :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | The kind of an allowlist decision recorded by a read.
data SerdeEventKind
  = -- | The value's tag is outside the serializer's allowlist.
    TypeBlocked
  | -- | The value's tag is declared by a type but outside the graph allowlist.
    TypeUnregistered
  | -- | A method named by the value is refused by the serializer.
    MethodBlocked
  deriving stock (Eq, Show)

-- | One allowlist decision, as observed by a listener.
data SerdeEvent = SerdeEvent
  { -- | The kind of the decision.
    serdeEventKind :: !SerdeEventKind
  , -- | The module part of the tag, empty when the tag has no dot.
    serdeEventModule :: !Text
  , -- | The name part of the tag.
    serdeEventName :: !Text
  , -- | The method name, for a method decision.
    serdeEventMethod :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | A serialized value: its type tag and its payload.
data TypedValue = TypedValue
  { -- | The tag that identifies the type of the payload.
    typedTag :: !TypeTag
  , -- | The encoded value itself.
    typedPayload :: !ByteString
  }
  deriving stock (Eq, Show)

-- | A serialization failure.
data SerdeError
  = -- | The encoding named by the value is not supported.
    UnknownEncoding !Text
  | -- | The tag does not name a type the caller requested.
    UnknownTypeTag !TypeTag
  | -- | The tag is not in the serializer's allowlist.
    BlockedType !TypeTag
  | -- | The payload cannot be decoded at the requested type.
    DecodeFailed !TypeTag !Text
  | -- | The value cannot be encoded.
    EncodeFailed !TypeTag !Text
  | -- | The serializer configuration is invalid.
    SerdeConfigError !Text
  | -- | The encrypted value names an unsupported cipher.
    UnsupportedCipher !Text
  | -- | The encrypted payload cannot be decrypted.
    DecryptionFailed !Text
  deriving stock (Eq, Show)

-- | The serializer configuration: the set of type tags a read may decode.
--
-- A tag is admitted only when it is a member of 'serdeAllowedTags'.
-- 'defaultSerdeConfig' always contains the built-in safe tags, so a graph only
-- adds the tags of its own state and channel types.
newtype SerdeConfig = SerdeConfig
  { -- | The type tags the serializer accepts.
    serdeAllowedTags :: Set TypeTag
  }
  deriving stock (Eq, Show)

-- | A type that can be written and read by the serializer.
--
-- An instance defines at least one of the two encoding pairs: the CBOR pair
-- ('serdePut' and 'serdeGet') or the raw-payload pair ('serdeEncode' and
-- 'serdeDecode'). The other pair is derived from it.
class SerdeType a where
  -- | The stable tag of the type.
  serdeTag :: Proxy a -> TypeTag

  -- | The tags reachable from the type, used to build an allowlist.
  serdeTags :: Proxy a -> Set TypeTag
  serdeTags proxy = Set.singleton (serdeTag proxy)

  -- | Encode a value as a CBOR term.
  --
  -- The default wraps the raw payload of 'serdeEncode' as a CBOR byte string.
  serdePut :: a -> Encoding
  serdePut = encodeBytes . serdeEncode

  -- | Decode a value from its CBOR term.
  --
  -- The default unwraps a CBOR byte string and hands it to 'serdeDecode'.
  serdeGet :: forall s. Decoder s a
  serdeGet = do
    payload <- decodeBytes
    case serdeDecode payload of
      Left reason -> fail (Text.unpack reason)
      Right value -> pure value

  -- | Encode a value into its payload.
  --
  -- The default serializes the CBOR term of 'serdePut'.
  serdeEncode :: a -> ByteString
  serdeEncode = toStrictByteString . serdePut

  -- | Decode a payload at this type.
  --
  -- The default deserializes the CBOR term of 'serdeGet' and rejects trailing
  -- bytes, so a payload with more than one value does not decode.
  serdeDecode :: ByteString -> Either Text a
  serdeDecode bytes =
    case deserialiseFromBytes serdeGet (ByteStringLazy.fromStrict bytes) of
      Left reason -> Left (Text.pack (show reason))
      Right (remaining, value)
        | ByteStringLazy.null remaining -> Right value
        | otherwise -> Left "trailing bytes after value"

-- | The serializer configuration that accepts the built-in tags, the two
-- delta channel values and @Send@.
defaultSerdeConfig :: SerdeConfig
defaultSerdeConfig = SerdeConfig (Set.fromList defaultTags)

-- | The tags accepted without an explicit allowlist entry.
defaultTags :: [TypeTag]
defaultTags =
  [ TypeTag "null"
  , TypeTag "bytes"
  , TypeTag "bool"
  , TypeTag "int"
  , TypeTag "float"
  , TypeTag "str"
  , TypeTag "list"
  , TypeTag "map"
  , TypeTag "tuple"
  , TypeTag "set"
  , TypeTag "seq"
  , TypeTag "date"
  , TypeTag "timestamp"
  , TypeTag "timezone"
  , TypeTag "uuid"
  , TypeTag "decimal"
  , TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"
  , TypeTag "LangGraph.Checkpoint.Serde.Types.Send"
  ]

-- | Return a configuration that also accepts the given tags.
withAllowedTags :: Set TypeTag -> SerdeConfig -> SerdeConfig
withAllowedTags tags config =
  config {serdeAllowedTags = Set.union tags (serdeAllowedTags config)}

-- | Encode a value as its type tag and payload.
--
-- The tag is 'serdeTag' of the requested type and the payload is the raw
-- payload of 'serdeEncode', so a 'ByteString' writes its own bytes under the
-- reserved @bytes@ tag and an absent value writes an empty payload under the
-- reserved @null@ tag.
dumpsTyped :: forall a. SerdeType a => a -> TypedValue
dumpsTyped value =
  TypedValue
    { typedTag = serdeTag (Proxy @a)
    , typedPayload = serdeEncode value
    }

-- | Decode a value at the requested type.
--
-- The tag is admitted only when it is in 'serdeAllowedTags'; the built-in safe
-- tags of 'defaultSerdeConfig' are always admitted. A tag the serializer does
-- not recognize is 'UnknownEncoding'; a tag for another declared type is
-- 'UnknownTypeTag'; a tag outside the configuration is 'BlockedType'; a
-- payload that does not decode is 'DecodeFailed'. No partial value is
-- returned for any of these failures.
loadsTyped :: forall a. SerdeType a => SerdeConfig -> TypedValue -> Either SerdeError a
loadsTyped config typed = fst (loadsTypedWithEvents config typed)

-- | Decode a value at the requested type and report the allowlist events.
--
-- The result is the same as 'loadsTyped'. A tag outside the allowlist adds one
-- event: 'TypeBlocked' for an unlisted tag and 'TypeUnregistered' for a tag
-- that the requested type declares but the graph allowlist omits. A tag in the
-- built-in safe set or in the allowlist adds no event. An unknown encoding, a
-- tag for another type and a payload that does not decode add no event.
loadsTypedWithEvents
  :: forall a. SerdeType a
  => SerdeConfig
  -> TypedValue
  -> (Either SerdeError a, [SerdeEvent])
loadsTypedWithEvents config typed
  | not (isDeclaredTypeTag (Proxy @a) config (typedTag typed)) =
      (Left (UnknownEncoding (unTypeTag (typedTag typed))), [])
  | not (Set.member (typedTag typed) (serdeAllowedTags config)) =
      ( Left (BlockedType (typedTag typed))
      , [blockedEvent config (Proxy @a) (typedTag typed)]
      )
  | typedTag typed /= serdeTag (Proxy @a) =
      (Left (UnknownTypeTag (typedTag typed)), [])
  | otherwise =
      case serdeDecode (typedPayload typed) of
        Left reason -> (Left (DecodeFailed (typedTag typed) reason), [])
        Right value -> (Right value, [])

-- | Whether a tag names a type the serializer knows, as opposed to an unknown
-- wire encoding.
--
-- The requested type's tag, the built-in tags, the configured allowlist and a
-- dotted tag that names a module and a type are all type tags. A bare tag that
-- is none of these is the name of an unrecognized wire encoding.
isDeclaredTypeTag :: SerdeType a => Proxy a -> SerdeConfig -> TypeTag -> Bool
isDeclaredTypeTag proxy config tag =
  tag == serdeTag proxy
    || Set.member tag (Set.fromList defaultTags)
    || Set.member tag (serdeAllowedTags config)
    || Set.member tag (serdeTags proxy)
    || Text.any (== '.') (unTypeTag tag)

-- | Build the event of an unlisted tag that the serializer blocks.
--
-- The module and name are the two parts of the tag around its last dot; the
-- method is absent because the decision is about a type.
typeBlockedEvent :: TypeTag -> SerdeEvent
typeBlockedEvent tag =
  let (moduleName, name) = splitTag (unTypeTag tag)
   in SerdeEvent
        { serdeEventKind = TypeBlocked
        , serdeEventModule = moduleName
        , serdeEventName = name
        , serdeEventMethod = Nothing
        }

-- | Build the event of a declared tag that is absent from the graph
-- allowlist.
--
-- This is the vocabulary of the Python @msgpack_unregistered_allowed@ case:
-- the requested type declares the tag, but the graph does not admit it, so the
-- read still blocks it.
typeUnregisteredEvent :: TypeTag -> SerdeEvent
typeUnregisteredEvent tag =
  let (moduleName, name) = splitTag (unTypeTag tag)
   in SerdeEvent
        { serdeEventKind = TypeUnregistered
        , serdeEventModule = moduleName
        , serdeEventName = name
        , serdeEventMethod = Nothing
        }

-- | Build the event of a method invocation the serializer refuses.
--
-- The module and name identify the type that declares the method, and the
-- method name is carried separately for the listener.
methodBlockedEvent :: Text -> Text -> Text -> SerdeEvent
methodBlockedEvent moduleName name method =
  SerdeEvent
    { serdeEventKind = MethodBlocked
    , serdeEventModule = moduleName
    , serdeEventName = name
    , serdeEventMethod = Just method
    }

-- | Choose the event for a tag outside the allowlist.
--
-- With no graph allowlist a tag is unlisted and the event is 'TypeBlocked'.
-- Once a graph has added its own tags, a tag its requested type declares but
-- the graph omits is 'TypeUnregistered'.
blockedEvent :: SerdeType a => SerdeConfig -> Proxy a -> TypeTag -> SerdeEvent
blockedEvent config proxy tag
  | hasCustomAllowlist config
  , tag == serdeTag proxy || Set.member tag (serdeTags proxy) =
      typeUnregisteredEvent tag
  | otherwise = typeBlockedEvent tag

-- | Whether the configuration has tags beyond the built-in safe set.
hasCustomAllowlist :: SerdeConfig -> Bool
hasCustomAllowlist config =
  serdeAllowedTags config /= serdeAllowedTags defaultSerdeConfig

-- | Split a tag into its module part and its name part at the last dot.
splitTag :: Text -> (Text, Text)
splitTag tag =
  case Text.breakOnEnd "." tag of
    ("", name) -> ("", name)
    (prefix, name) -> (Text.dropEnd 1 prefix, name)

-- | Prefix a payload with its length, so two fields can share one payload.
encodeField :: ByteString -> ByteString
encodeField payload =
  ByteString8.pack (show (ByteString.length payload)) <> ":" <> payload

-- | Split a payload written by 'encodeField' back into its fields.
decodeFields :: ByteString -> Either Text [ByteString]
decodeFields bytes
  | ByteString.null bytes = Right []
  | otherwise = do
      let (digits, rest) = ByteString8.break (== ':') bytes
      if ByteString.null rest
        then Left "missing field-length separator"
        else do
          lengthValue <-
            maybe (Left "invalid field length") Right (readMaybe (ByteString8.unpack digits))
          if lengthValue < 0
            then Left "negative field length"
            else do
              let afterSeparator = ByteString.drop 1 rest
              if ByteString.length afterSeparator < lengthValue
                then Left "truncated field"
                else do
                  let (field, remaining) = ByteString.splitAt lengthValue afterSeparator
                  (field :) <$> decodeFields remaining

-- | An integer payload, encoded as a CBOR integer.
instance SerdeType Int where
  serdeTag _ = TypeTag "int"
  serdePut = encodeInt
  serdeGet = decodeInt

-- | A floating-point payload, encoded as a CBOR double.
instance SerdeType Double where
  serdeTag _ = TypeTag "float"
  serdePut = encodeDouble
  serdeGet = decodeDouble

-- | A boolean payload, encoded as a CBOR boolean.
instance SerdeType Bool where
  serdeTag _ = TypeTag "bool"
  serdePut = encodeBool
  serdeGet = decodeBool

-- | A text payload, encoded as a CBOR text string.
instance SerdeType Text where
  serdeTag _ = TypeTag "str"
  serdePut = encodeString
  serdeGet = decodeString

-- | An absent value writes the reserved @null@ tag and an empty payload; a
-- present value writes its inner payload under the same tag.
instance SerdeType a => SerdeType (Maybe a) where
  serdeTag _ = TypeTag "null"
  serdeTags _ = Set.insert (TypeTag "null") (serdeTags (Proxy @a))
  serdeEncode Nothing = ByteString.empty
  serdeEncode (Just value) = encodeField (serdeEncode value)
  serdeDecode bytes
    | ByteString.null bytes = Right Nothing
    | otherwise = do
        fields <- decodeFields bytes
        case fields of
          [payload] -> Just <$> serdeDecode payload
          _ -> Left "Maybe payload must contain exactly one field"

-- | A raw byte payload, written as its own bytes under the reserved @bytes@
-- tag.
instance SerdeType ByteString where
  serdeTag _ = TypeTag "bytes"
  serdeEncode = id
  serdeDecode = Right
