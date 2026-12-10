module LangChain.Core.Messages.Content.NormalizeSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content.Normalize
    ( ContentNormalizable (..)
    , NormalizeTestMessage (..)
    )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.Normalize" $ do
    it "reads the content and metadata of a test message" $ do
      let content = String "Hello"
          metadata = Map.fromList [("key", String "value")]
          message = NormalizeTestMessage content metadata
      normalizableContent message `shouldBe` content
      normalizableResponseMetadata message `shouldBe` metadata

    it "replaces the content and keeps the metadata" $ do
      let content = String "before"
          metadata = Map.fromList [("key", String "value")]
          message = NormalizeTestMessage content metadata
          replacement =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("after" :: Text)
              ]
          updated = withNormalizableContent replacement message
      normalizableContent updated `shouldBe` replacement
      normalizableResponseMetadata updated `shouldBe` metadata

    it "replaces the metadata and keeps the content" $ do
      let content = object ["type" .= ("text" :: Text), "text" .= ("Hello" :: Text)]
          metadata = Map.fromList [("key", String "value")]
          replacement = Map.fromList [("source", String "norm")]
          message = NormalizeTestMessage content metadata
          updated = withNormalizableResponseMetadata replacement message
      normalizableContent updated `shouldBe` content
      normalizableResponseMetadata updated `shouldBe` replacement

    it "round trips the content and metadata through the four accessors" $ do
      let content =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("Hello" :: Text)
              ]
          metadata = Map.fromList [("source", String "norm")]
          message = NormalizeTestMessage content metadata
          roundTripped =
            withNormalizableContent (normalizableContent message)
              ( withNormalizableResponseMetadata
                  (normalizableResponseMetadata message)
                  message
              )
      roundTripped `shouldBe` message
