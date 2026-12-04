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
-- carries an absent value and @bytes@ a 'ByteString'. A read succeeds only when
-- the requested type's tag matches the value and the tag is in
-- 'serdeAllowedTags'. 'defaultSerdeConfig' always accepts the built-in safe
-- tags, and 'withAllowedTags' adds a graph's own tags.
module LangGraph.Checkpoint.Serde.Base
  ( TypeTag (..)
  , TypedValue (..)
  , SerdeError (..)
  , SerdeConfig (..)
  , SerdeType (..)
  , defaultSerdeConfig
  , withAllowedTags
  , dumpsTyped
  , loadsTyped
  , encodeField
  , decodeFields
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Text.Read (readMaybe)

-- | The stable identifier of a serialized type.
newtype TypeTag = TypeTag
  { -- | The text written alongside the payload.
    unTypeTag :: Text
  }
  deriving stock (Eq, Ord, Show)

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
newtype SerdeConfig = SerdeConfig
  { -- | The type tags the serializer accepts.
    serdeAllowedTags :: Set TypeTag
  }
  deriving stock (Eq, Show)

-- | A type that can be written and read by the serializer.
class SerdeType a where
  -- | The stable tag of the type.
  serdeTag :: Proxy a -> TypeTag

  -- | The tags reachable from the type, used to build an allowlist.
  serdeTags :: Proxy a -> Set TypeTag
  serdeTags proxy = Set.singleton (serdeTag proxy)

  -- | Encode a value into its payload.
  serdeEncode :: a -> ByteString

  -- | Decode a payload at this type.
  serdeDecode :: ByteString -> Either Text a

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
  , TypeTag "LangGraph.Checkpoint.Serde.Types.DeltaSnapshot"
  , TypeTag "LangGraph.Checkpoint.Serde.Types.Send"
  ]

-- | Return a configuration that also accepts the given tags.
withAllowedTags :: Set TypeTag -> SerdeConfig -> SerdeConfig
withAllowedTags tags config =
  config {serdeAllowedTags = Set.union tags (serdeAllowedTags config)}

-- | Encode a value as its type tag and payload.
dumpsTyped :: forall a. SerdeType a => a -> TypedValue
dumpsTyped value =
  TypedValue
    { typedTag = serdeTag (Proxy @a)
    , typedPayload = serdeEncode value
    }

-- | Decode a value at the requested type.
--
-- A tag for another type is 'UnknownTypeTag'; a tag outside the configuration
-- is 'BlockedType'; a payload that does not decode is 'DecodeFailed'.
loadsTyped :: forall a. SerdeType a => SerdeConfig -> TypedValue -> Either SerdeError a
loadsTyped config typed
  | typedTag typed /= serdeTag (Proxy @a) =
      Left (UnknownTypeTag (typedTag typed))
  | not (Set.member (typedTag typed) (serdeAllowedTags config)) =
      Left (BlockedType (typedTag typed))
  | otherwise =
      case serdeDecode (typedPayload typed) of
        Left reason -> Left (DecodeFailed (typedTag typed) reason)
        Right value -> Right value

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

-- | An integer payload.
instance SerdeType Int where
  serdeTag _ = TypeTag "int"
  serdeEncode = ByteString8.pack . show
  serdeDecode bytes =
    maybe (Left "invalid integer") Right (readMaybe (ByteString8.unpack bytes))

-- | A floating-point payload.
instance SerdeType Double where
  serdeTag _ = TypeTag "float"
  serdeEncode = ByteString8.pack . show
  serdeDecode bytes =
    maybe (Left "invalid floating-point number") Right (readMaybe (ByteString8.unpack bytes))

-- | A boolean payload.
instance SerdeType Bool where
  serdeTag _ = TypeTag "bool"
  serdeEncode True = ByteString8.pack "true"
  serdeEncode False = ByteString8.pack "false"
  serdeDecode bytes =
    case ByteString8.unpack bytes of
      "true" -> Right True
      "false" -> Right False
      other -> Left ("invalid boolean: " <> Text.pack other)

-- | A text payload.
instance SerdeType Text where
  serdeTag _ = TypeTag "str"
  serdeEncode = TextEncoding.encodeUtf8
  serdeDecode bytes =
    case TextEncoding.decodeUtf8' bytes of
      Left exception -> Left (Text.pack (show exception))
      Right text -> Right text

-- | A raw byte payload.
instance SerdeType ByteString where
  serdeTag _ = TypeTag "bytes"
  serdeEncode = id
  serdeDecode = Right
