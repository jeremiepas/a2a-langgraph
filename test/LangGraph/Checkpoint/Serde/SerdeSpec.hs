module LangGraph.Checkpoint.Serde.SerdeSpec (spec) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig (..)
  , SerdeError (..)
  , SerdeEvent (..)
  , SerdeEventKind (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  , loadsTypedWithEvents
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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

    it "rejects a tag for another type" $ do
      loadsTyped defaultSerdeConfig (dumpsTyped True)
        `shouldBe` (Left (UnknownTypeTag (TypeTag "bool")) :: Either SerdeError Int)

    it "reports a payload that cannot be decoded as DecodeFailed" $ do
      let typed = TypedValue (TypeTag "int") (ByteString8.pack "not-cbor")
      (loadsTyped defaultSerdeConfig typed :: Either SerdeError Int)
        `shouldSatisfy` \case
          Left (DecodeFailed (TypeTag "int") _) -> True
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
