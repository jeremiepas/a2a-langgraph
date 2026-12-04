module LangGraph.Checkpoint.Serde.SerdeSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import Data.Decimal (Decimal, DecimalRaw (..))
import qualified Data.Map as Map
import Data.Proxy (Proxy (..))
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (TimeZone (..))
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig (..)
  , SerdeError (..)
  , SerdeEvent (..)
  , SerdeEventKind (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , decodeFields
  , defaultSerdeConfig
  , dumpsTyped
  , encodeField
  , loadsTyped
  , loadsTypedWithEvents
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.JsonPlus (recordSerdeTags)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldSatisfy)

-- | A caller-declared type that defines only the raw payload pair.
newtype Other = Other Int
  deriving stock (Eq, Show)

-- | The tag of 'Other' names a module and a type, as a record tag does.
instance SerdeType Other where
  serdeTag _ = TypeTag "tests.Other"
  serdeEncode (Other number) = ByteString8.pack (show number)
  serdeDecode bytes =
    case reads (ByteString8.unpack bytes) of
      [(number, "")] -> Right (Other number)
      _ -> Left "invalid Other"

-- | A caller-declared record whose tag set is filled by 'recordSerdeTags'.
data Point = Point Int Int
  deriving stock (Eq, Show)

-- | The stable tag of 'Point'.
pointTag :: TypeTag
pointTag = TypeTag "my.app.Point"

-- | The serializer declaration of 'Point', with its fields collected by
-- 'recordSerdeTags' and an explicit encoder and decoder.
instance SerdeType Point where
  serdeTag _ = pointTag
  serdeTags _ =
    recordSerdeTags pointTag
      [ serdeTags (Proxy @Int)
      , serdeTags (Proxy @Int)
      ]
  serdeEncode (Point x y) =
    encodeField (serdeEncode x) <> encodeField (serdeEncode y)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [xField, yField] -> Point <$> serdeDecode xField <*> serdeDecode yField
      _ -> Left "Point payload must contain exactly two fields"

-- | A record field whose value is itself a record.
newtype Inner = Inner
  { innerLabel :: Text.Text
  }
  deriving stock (Eq, Show)

-- | The serializer declaration of 'Inner'.
instance SerdeType Inner where
  serdeTag _ = TypeTag "tests.Inner"
  serdeEncode (Inner label) = serdeEncode label
  serdeDecode bytes = Inner <$> serdeDecode bytes

-- | A record with a text, an integer, a date, a UUID, a decimal, a set and a
-- nested record, as the rich-field scenario requires.
data Sample = Sample
  { sampleText :: Text.Text
  , sampleCount :: Int
  , sampleDay :: Day
  , sampleId :: UUID
  , sampleAmount :: Decimal
  , sampleNumbers :: Set.Set Int
  , sampleInner :: Inner
  }
  deriving stock (Eq, Show)

-- | The serializer declaration of 'Sample'.
instance SerdeType Sample where
  serdeTag _ = TypeTag "tests.Sample"
  serdeTags _ =
    Set.insert
      (TypeTag "tests.Sample")
      ( Set.unions
          [ serdeTags (Proxy @Text.Text)
          , serdeTags (Proxy @Int)
          , serdeTags (Proxy @Day)
          , serdeTags (Proxy @UUID)
          , serdeTags (Proxy @Decimal)
          , serdeTags (Proxy @(Set.Set Int))
          , serdeTags (Proxy @Inner)
          ]
      )
  serdeEncode sample =
    encodeField (serdeEncode (sampleText sample))
      <> encodeField (serdeEncode (sampleCount sample))
      <> encodeField (serdeEncode (sampleDay sample))
      <> encodeField (serdeEncode (sampleId sample))
      <> encodeField (serdeEncode (sampleAmount sample))
      <> encodeField (serdeEncode (sampleNumbers sample))
      <> encodeField (serdeEncode (sampleInner sample))
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [textField, countField, dayField, idField, amountField, numbersField, innerField] ->
        Sample
          <$> serdeDecode textField
          <*> serdeDecode countField
          <*> serdeDecode dayField
          <*> serdeDecode idField
          <*> serdeDecode amountField
          <*> serdeDecode numbersField
          <*> serdeDecode innerField
      remaining
        | length remaining < 7 -> Left "truncated Sample payload"
        | otherwise -> Left "Sample payload must contain exactly seven fields"

-- | An enumeration with three nullary constructors.
data Color = Red | Green | Blue
  deriving stock (Eq, Show, Enum, Bounded)

-- | The serializer declaration of 'Color'.
instance SerdeType Color where
  serdeTag _ = TypeTag "tests.Color"
  serdeEncode color = serdeEncode (Text.pack (show color))
  serdeDecode bytes = do
    name <- serdeDecode bytes
    case (name :: Text.Text) of
      "Red" -> Right Red
      "Green" -> Right Green
      "Blue" -> Right Blue
      _ -> Left "invalid Color"

-- | The record used by the rich-field scenario.
sampleRecord :: Sample
sampleRecord =
  Sample
    { sampleText = Text.pack "foo"
    , sampleCount = 1
    , sampleDay = fromGregorian 2024 4 19
    , sampleId = sampleUuid
    , sampleAmount = Decimal 5 110101
    , sampleNumbers = Set.fromList [1, 2, 3]
    , sampleInner = Inner (Text.pack "hello")
    }

-- | The UUID @00000000-0000-0000-0000-000000000001@.
sampleUuid :: UUID
sampleUuid =
  case UUID.fromString "00000000-0000-0000-0000-000000000001" of
    Just identifier -> identifier
    Nothing -> error "invalid sample UUID"

-- | Write a value and read it back at the same type through the default
-- configuration.
roundTripDefault :: forall a. (Eq a, Show a, SerdeType a) => a -> Expectation
roundTripDefault value =
  (loadsTyped defaultSerdeConfig (dumpsTyped value) :: Either SerdeError a)
    `shouldBe` Right value

-- | Write a value and read it back at the same type, widening the allowlist to
-- the tags the type declares.
roundTripWithTags :: forall a. (Eq a, Show a, SerdeType a) => a -> Expectation
roundTripWithTags value =
  let typed = dumpsTyped value
      config = withAllowedTags (serdeTags (Proxy @a)) defaultSerdeConfig
   in loadsTyped config typed `shouldBe` Right value

-- | The tests of the serializer core definitions.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Serde.Base" $ do
  describe "TypeTag" $ do
    it "compares two tags by their text" $ do
      TypeTag "int" `shouldBe` TypeTag "int"
      TypeTag "int" `shouldSatisfy` (/= TypeTag "str")

  describe "TypedValue" $ do
    it "compares two values by their tag and payload" $ do
      let value = TypedValue (TypeTag "str") (ByteString8.pack "hello")
          same = TypedValue (TypeTag "str") (ByteString8.pack "hello")
          otherTag = TypedValue (TypeTag "bytes") (ByteString8.pack "hello")
          otherPayload = TypedValue (TypeTag "str") (ByteString8.pack "world")
      value `shouldBe` same
      value `shouldSatisfy` (/= otherTag)
      value `shouldSatisfy` (/= otherPayload)

  describe "SerdeConfig" $ do
    it "compares two configurations by their allowed tags" $ do
      let tags = Set.fromList [TypeTag "int", TypeTag "str"]
      SerdeConfig tags `shouldBe` SerdeConfig tags
      SerdeConfig tags `shouldSatisfy` (/= SerdeConfig (Set.singleton (TypeTag "int")))

  describe "SerdeError" $ do
    it "compares an UnknownEncoding error by its encoding name" $ do
      UnknownEncoding "pickle" `shouldBe` UnknownEncoding "pickle"
      UnknownEncoding "pickle" `shouldSatisfy` (/= UnknownEncoding "cbor")

  describe "dumpsTyped and loadsTyped" $ do
    it "round-trips a boolean through the CBOR encoding" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped True) :: Either SerdeError Bool)
        `shouldBe` Right True

    it "round-trips an integer through the CBOR encoding" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped (42 :: Int)) :: Either SerdeError Int)
        `shouldBe` Right 42

    it "round-trips a floating-point number through the CBOR encoding" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped (1.5 :: Double)) :: Either SerdeError Double)
        `shouldBe` Right 1.5

    it "round-trips text through the CBOR encoding" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped (Text.pack "hello")) :: Either SerdeError Text.Text)
        `shouldBe` Right (Text.pack "hello")

    it "round-trips a list through the CBOR encoding" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped ([1, 2, 3] :: [Int])) :: Either SerdeError [Int])
        `shouldBe` Right [1, 2, 3]

    it "round-trips a map through the CBOR encoding" $ do
      let value = Map.fromList [(Text.pack "one", 1 :: Int), (Text.pack "two", 2)]
      (loadsTyped defaultSerdeConfig (dumpsTyped value) :: Either SerdeError (Map.Map Text.Text Int))
        `shouldBe` Right value

    it "round-trips a map whose keys are tuples through the CBOR encoding" $ do
      let value = Map.fromList [((1, 2, 3) :: (Int, Int, Int), 45 :: Int)]
      ( loadsTyped defaultSerdeConfig (dumpsTyped value)
          :: Either SerdeError (Map.Map (Int, Int, Int) Int)
        )
        `shouldBe` Right value

    it "round-trips a set through the CBOR encoding" $
      roundTripDefault (Set.fromList [1, 2, 3] :: Set.Set Int)

    it "round-trips a sequence through the CBOR encoding" $
      roundTripDefault (Seq.fromList [1, 2, 3] :: Seq Int)

    it "round-trips a four-element tuple through the CBOR encoding" $
      roundTripDefault ((1, "two", True, 4.5) :: (Int, Text.Text, Bool, Double))

    it "round-trips a date through the CBOR encoding" $
      roundTripDefault (fromGregorian 2024 4 19 :: Day)

    it "round-trips an instant through the CBOR encoding" $
      roundTripDefault (UTCTime (fromGregorian 2024 4 19) 3600 :: UTCTime)

    it "round-trips a time zone through the CBOR encoding" $
      roundTripDefault (TimeZone (-300) False "EST" :: TimeZone)

    it "round-trips a UUID through the CBOR encoding" $
      roundTripDefault sampleUuid

    it "round-trips a decimal number through the CBOR encoding" $
      roundTripDefault (Decimal 5 110101 :: Decimal)

    it "round-trips a record with rich fields through the CBOR encoding" $
      roundTripWithTags sampleRecord

    it "round-trips a record whose field is itself a record" $
      roundTripWithTags (Inner (Text.pack "nested"))

    it "round-trips every constructor of an enum through the CBOR encoding" $
      mapM_ roundTripWithTags [Red, Green, Blue]

    it "round-trips a byte string under the reserved bytes tag" $ do
      let bytes = ByteString8.pack "my bytes"
          typed = dumpsTyped bytes
      typedTag typed `shouldBe` TypeTag "bytes"
      typedPayload typed `shouldBe` bytes
      (loadsTyped defaultSerdeConfig typed :: Either SerdeError ByteString)
        `shouldBe` Right bytes

    it "writes Nothing as the reserved null tag with an empty payload" $ do
      let typed = dumpsTyped (Nothing :: Maybe Int)
      typedTag typed `shouldBe` TypeTag "null"
      typedPayload typed `shouldBe` ByteString8.pack ""
      (loadsTyped defaultSerdeConfig typed :: Either SerdeError (Maybe Int))
        `shouldBe` Right Nothing

    it "round-trips a caller-declared type that defines only the raw payload pair" $ do
      let config = withAllowedTags (Set.singleton (TypeTag "tests.Other")) defaultSerdeConfig
      (loadsTyped config (dumpsTyped (Other 7)) :: Either SerdeError Other)
        `shouldBe` Right (Other 7)

    it "collects a record's own tag and field tags with recordSerdeTags" $
      serdeTags (Proxy @Point)
        `shouldBe` Set.fromList [pointTag, TypeTag "int"]

    it "round-trips a caller-declared Point after adding its tag to the allowlist" $ do
      let config = withAllowedTags (serdeTags (Proxy @Point)) defaultSerdeConfig
      (loadsTyped config (dumpsTyped (Point 3 4)) :: Either SerdeError Point)
        `shouldBe` Right (Point 3 4)

    it "blocks an unlisted type with BlockedType" $ do
      let config = withAllowedTags (Set.singleton (TypeTag "tests.Sample")) defaultSerdeConfig
      (loadsTyped config (dumpsTyped (Other 7)) :: Either SerdeError Other)
        `shouldBe` Left (BlockedType (TypeTag "tests.Other"))

    it "blocks a caller-declared type without an allowlist entry" $ do
      (loadsTyped defaultSerdeConfig (dumpsTyped (Point 3 4)) :: Either SerdeError Point)
        `shouldBe` Left (BlockedType pointTag)

    it "accepts a listed type" $ do
      let config = withAllowedTags (Set.singleton (TypeTag "tests.Sample")) defaultSerdeConfig
      (loadsTyped config (dumpsTyped sampleRecord) :: Either SerdeError Sample)
        `shouldBe` Right sampleRecord

    it "rejects an unknown wire encoding with UnknownEncoding" $ do
      let typed = TypedValue (TypeTag "pickle") (ByteString8.pack "")
      (loadsTyped defaultSerdeConfig typed :: Either SerdeError Int)
        `shouldBe` Left (UnknownEncoding "pickle")

    it "rejects a tag for another type with UnknownTypeTag" $ do
      loadsTyped defaultSerdeConfig (dumpsTyped True)
        `shouldBe` (Left (UnknownTypeTag (TypeTag "bool")) :: Either SerdeError Int)

    it "reports a payload that cannot be decoded as DecodeFailed" $ do
      let typed = TypedValue (TypeTag "int") (ByteString8.pack "not-cbor")
      (loadsTyped defaultSerdeConfig typed :: Either SerdeError Int)
        `shouldSatisfy` \case
          Left (DecodeFailed (TypeTag "int") _) -> True
          _ -> False

    it "rejects a truncated payload with DecodeFailed and a truncation reason" $ do
      let config = withAllowedTags (serdeTags (Proxy @Sample)) defaultSerdeConfig
          firstField = encodeField (serdeEncode (sampleText sampleRecord))
          truncated = TypedValue (TypeTag "tests.Sample") firstField
      (loadsTyped config truncated :: Either SerdeError Sample)
        `shouldSatisfy` \case
          Left (DecodeFailed (TypeTag "tests.Sample") reason) ->
            Text.isInfixOf "truncat" (Text.toLower reason)
          _ -> False

    it "rejects a wrong field type with DecodeFailed" $ do
      let config = withAllowedTags (serdeTags (Proxy @Sample)) defaultSerdeConfig
          payload =
            ByteString.concat
              [ encodeField (serdeEncode (sampleText sampleRecord))
              , encodeField (serdeEncode (Text.pack "not-a-number"))
              , encodeField (serdeEncode (sampleDay sampleRecord))
              , encodeField (serdeEncode (sampleId sampleRecord))
              , encodeField (serdeEncode (sampleAmount sampleRecord))
              , encodeField (serdeEncode (sampleNumbers sampleRecord))
              , encodeField (serdeEncode (sampleInner sampleRecord))
              ]
          typed = TypedValue (TypeTag "tests.Sample") payload
      (loadsTyped config typed :: Either SerdeError Sample)
        `shouldSatisfy` \case
          Left (DecodeFailed (TypeTag "tests.Sample") _) -> True
          _ -> False

  describe "loadsTypedWithEvents" $ do
    it "emits one blocked-type event for a tag outside the allowlist" $ do
      (loadsTypedWithEvents defaultSerdeConfig (dumpsTyped (Other 7)) :: (Either SerdeError Other, [SerdeEvent]))
        `shouldBe` ( Left (BlockedType (TypeTag "tests.Other"))
                   , [SerdeEvent TypeBlocked "tests" "Other" Nothing]
                   )

    it "emits no event for a type in the allowlist" $ do
      let config = withAllowedTags (Set.singleton (TypeTag "tests.Other")) defaultSerdeConfig
      (loadsTypedWithEvents config (dumpsTyped (Other 7)) :: (Either SerdeError Other, [SerdeEvent]))
        `shouldBe` (Right (Other 7), [])
