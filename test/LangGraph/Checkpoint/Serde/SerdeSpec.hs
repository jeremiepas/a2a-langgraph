module LangGraph.Checkpoint.Serde.SerdeSpec (spec) where

import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.Set as Set
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig (..)
  , SerdeError (..)
  , TypeTag (..)
  , TypedValue (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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
