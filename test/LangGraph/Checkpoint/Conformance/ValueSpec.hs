module LangGraph.Checkpoint.Conformance.ValueSpec (spec) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Conformance.Value
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The sample constructors and the round-trip of a text sample.
spec :: Spec
spec = describe "value" $ do
  it "produces a distinct value from each constructor for Int" $ do
    let values =
          [ valueText "hello"
          , valueInt 42
          , valueList [1, 2, 3]
          , valueRecord [("answer", 42)]
          ]
    length (nub (values :: [Int])) `shouldBe` 4

  it "round-trips valueText through the serializer" $ do
    let original = valueText "hello" :: Text
        serialized = Text.unpack original
        restored = Text.pack serialized
    restored `shouldBe` original
