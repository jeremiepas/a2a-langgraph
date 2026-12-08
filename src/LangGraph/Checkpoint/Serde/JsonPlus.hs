-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The default serializer: built-in value tags, per-type encoders and the
-- allowlist hook of the MessagePack wire format.
--
-- This module supplies the CBOR encoders and decoders for the built-in value
-- types. A list, a map, a set, a sequence and a tuple each carry their own
-- stable tag and encode their elements as CBOR terms, so a map key can itself
-- be a tuple. Dates, timestamps, time zones, UUIDs and decimals each carry a
-- stable scalar tag, and a caller declares a record or an enum with an
-- ordinary 'SerdeType' instance.
--
-- The built-in tags are @list@, @map@, @tuple@, @set@ and @seq@ for the
-- containers and @date@, @timestamp@, @timezone@, @uuid@ and @decimal@ for the
-- scalar values; the primitive tags @bool@, @int@, @float@, @str@, @bytes@ and
-- @null@ come from "LangGraph.Checkpoint.Serde.Base". A caller's record or
-- enum uses its declared tag, normally a qualified name such as
-- @my.app.Point@, so a read at that type is admitted only once the tag is in
-- the serializer allowlist.
module LangGraph.Checkpoint.Serde.JsonPlus
  ( recordSerdeTags
  ) where

import Codec.CBOR.Decoding
  ( decodeBool
  , decodeBytes
  , decodeInteger
  , decodeInt
  , decodeListLen
  , decodeListLenOf
  , decodeMapLen
  , decodeString
  )
import Codec.CBOR.Encoding
  ( encodeBool
  , encodeBytes
  , encodeInteger
  , encodeInt
  , encodeListLen
  , encodeMapLen
  , encodeString
  )
import Control.Monad (replicateM)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Decimal (Decimal, DecimalRaw (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time.Calendar (Day, fromGregorianValid, toGregorian)
import Data.Time.Clock
  ( UTCTime (..)
  , diffTimeToPicoseconds
  , picosecondsToDiffTime
  )
import Data.Time.LocalTime (TimeZone (..))
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import LangGraph.Checkpoint.Serde.Base
  ( SerdeType (..)
  , TypeTag (..)
  )

-- | Fill a record's 'serdeTags' from its own tag and the tag sets of its
-- fields.
--
-- A caller declares a record with a stable tag and an explicit encoder and
-- decoder; this helper makes the allowlist collector reach every field:
--
-- @
-- data Point = Point Int Int
--
-- instance 'SerdeType' Point where
--   serdeTag _ = TypeTag "my.app.Point"
--   serdeTags _ =
--     'recordSerdeTags'
--       (TypeTag "my.app.Point")
--       [serdeTags (Proxy \@Int), serdeTags (Proxy \@Int)]
--   serdePut (Point x y) =
--     'encodeListLen' 2 <> 'encodeInt' x <> 'encodeInt' y
--   serdeGet = do
--     'decodeListLenOf' 2
--     Point \<$\> 'decodeInt' \<*\> 'decodeInt'
-- @
recordSerdeTags :: TypeTag -> [Set TypeTag] -> Set TypeTag
recordSerdeTags tag fieldTags = Set.insert tag (Set.unions fieldTags)

-- | The stable serializer tag of a list.
listTag :: TypeTag
listTag = TypeTag "list"

-- | The stable serializer tag of a map.
mapTag :: TypeTag
mapTag = TypeTag "map"

-- | The stable serializer tag of a tuple.
tupleTag :: TypeTag
tupleTag = TypeTag "tuple"

-- | The stable serializer tag of a set.
setTag :: TypeTag
setTag = TypeTag "set"

-- | The stable serializer tag of a sequence.
sequenceTag :: TypeTag
sequenceTag = TypeTag "seq"

-- | The stable serializer tag of a date.
dayTag :: TypeTag
dayTag = TypeTag "date"

-- | The stable serializer tag of an instant in time.
timestampTag :: TypeTag
timestampTag = TypeTag "timestamp"

-- | The stable serializer tag of a time zone.
timeZoneTag :: TypeTag
timeZoneTag = TypeTag "timezone"

-- | The stable serializer tag of a UUID.
uuidTag :: TypeTag
uuidTag = TypeTag "uuid"

-- | The stable serializer tag of a decimal number.
decimalTag :: TypeTag
decimalTag = TypeTag "decimal"

-- | A list payload, encoded as a CBOR array of its elements.
instance SerdeType a => SerdeType [a] where
  serdeTag _ = listTag
  serdeTags _ = Set.insert listTag (serdeTags (Proxy @a))
  serdePut values =
    encodeListLen (fromIntegral (length values))
      <> foldMap serdePut values
  serdeGet = do
    count <- decodeListLen
    replicateM count serdeGet

-- | A map payload, encoded as a CBOR map from each key's term to its value's
-- term.
instance (Ord k, SerdeType k, SerdeType v) => SerdeType (Map k v) where
  serdeTag _ = mapTag
  serdeTags _ =
    Set.insert mapTag (Set.union (serdeTags (Proxy @k)) (serdeTags (Proxy @v)))
  serdePut values =
    encodeMapLen (fromIntegral (Map.size values))
      <> foldMap (\(key, value) -> serdePut key <> serdePut value) (Map.toList values)
  serdeGet = do
    count <- decodeMapLen
    pairs <- replicateM count ((,) <$> serdeGet <*> serdeGet)
    pure (Map.fromList pairs)

-- | A set payload, encoded as a sorted CBOR array of its elements.
instance (Ord a, SerdeType a) => SerdeType (Set a) where
  serdeTag _ = setTag
  serdeTags _ = Set.insert setTag (serdeTags (Proxy @a))
  serdePut values =
    encodeListLen (fromIntegral (Set.size values))
      <> foldMap serdePut (Set.toAscList values)
  serdeGet = do
    count <- decodeListLen
    Set.fromList <$> replicateM count serdeGet

-- | A sequence payload, encoded as a CBOR array of its elements.
instance SerdeType a => SerdeType (Seq a) where
  serdeTag _ = sequenceTag
  serdeTags _ = Set.insert sequenceTag (serdeTags (Proxy @a))
  serdePut values =
    encodeListLen (fromIntegral (Seq.length values))
      <> foldMap serdePut values
  serdeGet = do
    count <- decodeListLen
    Seq.fromList <$> replicateM count serdeGet

-- | A unit payload, encoded as an empty CBOR array under the tuple tag.
instance SerdeType () where
  serdeTag _ = tupleTag
  serdePut () = encodeListLen 0
  serdeGet = decodeListLenOf 0 >> pure ()

-- | A pair payload, encoded as a CBOR array of two elements.
instance (SerdeType a, SerdeType b) => SerdeType (a, b) where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert tupleTag (Set.union (serdeTags (Proxy @a)) (serdeTags (Proxy @b)))
  serdePut (first, second) =
    encodeListLen 2 <> serdePut first <> serdePut second
  serdeGet = do
    decodeListLenOf 2
    (,) <$> serdeGet <*> serdeGet

-- | A triple payload, encoded as a CBOR array of three elements.
instance (SerdeType a, SerdeType b, SerdeType c) => SerdeType (a, b, c) where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          ]
      )
  serdePut (first, second, third) =
    encodeListLen 3 <> serdePut first <> serdePut second <> serdePut third
  serdeGet = do
    decodeListLenOf 3
    (,,) <$> serdeGet <*> serdeGet <*> serdeGet

-- | A four-element tuple payload, encoded as a CBOR array of four elements.
instance
  (SerdeType a, SerdeType b, SerdeType c, SerdeType d) =>
  SerdeType (a, b, c, d)
  where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          , serdeTags (Proxy @d)
          ]
      )
  serdePut (first, second, third, fourth) =
    encodeListLen 4
      <> serdePut first
      <> serdePut second
      <> serdePut third
      <> serdePut fourth
  serdeGet = do
    decodeListLenOf 4
    (,,,) <$> serdeGet <*> serdeGet <*> serdeGet <*> serdeGet

-- | A five-element tuple payload, encoded as a CBOR array of five elements.
instance
  (SerdeType a, SerdeType b, SerdeType c, SerdeType d, SerdeType e) =>
  SerdeType (a, b, c, d, e)
  where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          , serdeTags (Proxy @d)
          , serdeTags (Proxy @e)
          ]
      )
  serdePut (first, second, third, fourth, fifth) =
    encodeListLen 5
      <> serdePut first
      <> serdePut second
      <> serdePut third
      <> serdePut fourth
      <> serdePut fifth
  serdeGet = do
    decodeListLenOf 5
    (,,,,) <$> serdeGet <*> serdeGet <*> serdeGet <*> serdeGet <*> serdeGet

-- | A six-element tuple payload, encoded as a CBOR array of six elements.
instance
  ( SerdeType a
  , SerdeType b
  , SerdeType c
  , SerdeType d
  , SerdeType e
  , SerdeType f
  ) =>
  SerdeType (a, b, c, d, e, f)
  where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          , serdeTags (Proxy @d)
          , serdeTags (Proxy @e)
          , serdeTags (Proxy @f)
          ]
      )
  serdePut (first, second, third, fourth, fifth, sixth) =
    encodeListLen 6
      <> serdePut first
      <> serdePut second
      <> serdePut third
      <> serdePut fourth
      <> serdePut fifth
      <> serdePut sixth
  serdeGet = do
    decodeListLenOf 6
    (,,,,,)
      <$> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet

-- | A seven-element tuple payload, encoded as a CBOR array of seven elements.
instance
  ( SerdeType a
  , SerdeType b
  , SerdeType c
  , SerdeType d
  , SerdeType e
  , SerdeType f
  , SerdeType g
  ) =>
  SerdeType (a, b, c, d, e, f, g)
  where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          , serdeTags (Proxy @d)
          , serdeTags (Proxy @e)
          , serdeTags (Proxy @f)
          , serdeTags (Proxy @g)
          ]
      )
  serdePut (first, second, third, fourth, fifth, sixth, seventh) =
    encodeListLen 7
      <> serdePut first
      <> serdePut second
      <> serdePut third
      <> serdePut fourth
      <> serdePut fifth
      <> serdePut sixth
      <> serdePut seventh
  serdeGet = do
    decodeListLenOf 7
    (,,,,,,)
      <$> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet

-- | An eight-element tuple payload, encoded as a CBOR array of eight elements.
instance
  ( SerdeType a
  , SerdeType b
  , SerdeType c
  , SerdeType d
  , SerdeType e
  , SerdeType f
  , SerdeType g
  , SerdeType h
  ) =>
  SerdeType (a, b, c, d, e, f, g, h)
  where
  serdeTag _ = tupleTag
  serdeTags _ =
    Set.insert
      tupleTag
      ( Set.unions
          [ serdeTags (Proxy @a)
          , serdeTags (Proxy @b)
          , serdeTags (Proxy @c)
          , serdeTags (Proxy @d)
          , serdeTags (Proxy @e)
          , serdeTags (Proxy @f)
          , serdeTags (Proxy @g)
          , serdeTags (Proxy @h)
          ]
      )
  serdePut (first, second, third, fourth, fifth, sixth, seventh, eighth) =
    encodeListLen 8
      <> serdePut first
      <> serdePut second
      <> serdePut third
      <> serdePut fourth
      <> serdePut fifth
      <> serdePut sixth
      <> serdePut seventh
      <> serdePut eighth
  serdeGet = do
    decodeListLenOf 8
    (,,,,,,,)
      <$> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet
      <*> serdeGet

-- | A date payload, encoded as a year, a month and a day.
instance SerdeType Day where
  serdeTag _ = dayTag
  serdePut day =
    let (year, month, dayOfMonth) = toGregorian day
     in encodeListLen 3
          <> encodeInteger year
          <> encodeInt month
          <> encodeInt dayOfMonth
  serdeGet = do
    decodeListLenOf 3
    year <- decodeInteger
    month <- decodeInt
    dayOfMonth <- decodeInt
    case fromGregorianValid year month dayOfMonth of
      Just day -> pure day
      Nothing -> fail "invalid date"

-- | An instant payload, encoded as a date and a count of picoseconds.
instance SerdeType UTCTime where
  serdeTag _ = timestampTag
  serdePut time =
    encodeListLen 2
      <> serdePut (utctDay time)
      <> encodeInteger (diffTimeToPicoseconds (utctDayTime time))
  serdeGet = do
    decodeListLenOf 2
    day <- serdeGet
    picoseconds <- decodeInteger
    pure (UTCTime day (picosecondsToDiffTime picoseconds))

-- | A time zone payload, encoded as its offset, summer-time flag and name.
instance SerdeType TimeZone where
  serdeTag _ = timeZoneTag
  serdePut zone =
    encodeListLen 3
      <> encodeInt (timeZoneMinutes zone)
      <> encodeBool (timeZoneSummerOnly zone)
      <> encodeString (Text.pack (timeZoneName zone))
  serdeGet = do
    decodeListLenOf 3
    minutes <- decodeInt
    summerOnly <- decodeBool
    name <- decodeString
    pure (TimeZone minutes summerOnly (Text.unpack name))

-- | A UUID payload, encoded as its sixteen bytes.
instance SerdeType UUID where
  serdeTag _ = uuidTag
  serdePut identifier =
    encodeBytes (ByteStringLazy.toStrict (UUID.toByteString identifier))
  serdeGet = do
    bytes <- decodeBytes
    case UUID.fromByteString (ByteStringLazy.fromStrict bytes) of
      Just identifier -> pure identifier
      Nothing -> fail "invalid UUID"

-- | A decimal payload, encoded as its scale and its mantissa.
instance SerdeType Decimal where
  serdeTag _ = decimalTag
  serdePut value =
    encodeListLen 2
      <> encodeInt (fromIntegral (decimalPlaces value))
      <> encodeInteger (decimalMantissa value)
  serdeGet = do
    decodeListLenOf 2
    places <- decodeInt
    mantissa <- decodeInteger
    if places < 0 || places > 255
      then fail "invalid decimal scale"
      else pure (Decimal (fromIntegral places) mantissa)
