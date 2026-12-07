module LangChain.Core.OutputsSpec (spec) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson.Key (fromText)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages (Content (..), Message (..), aiMessage)
import LangChain.Core.Outputs.ChatGeneration
  ( ChatGeneration (..)
  , chatGeneration
  )
import LangChain.Core.Outputs.Generation
  ( GenerationChunk (..)
  , mergeGenerationInfo
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the result types and their concatenation.
spec :: Spec
spec = do
  describe "LangChain.Core.Outputs.Generation" $ do
    it "concatenates Hel and lo to Hello and merges the info a and b" $ do
      let left =
            GenerationChunk
              { generationChunkText = "Hel"
              , generationChunkInfo = Just (info [("a", toJSON (1 :: Int))])
              }
          right =
            GenerationChunk
              { generationChunkText = "lo"
              , generationChunkInfo = Just (info [("b", toJSON (2 :: Int))])
              }
          expected =
            GenerationChunk
              { generationChunkText = "Hello"
              , generationChunkInfo =
                  Just (info [("a", toJSON (1 :: Int)), ("b", toJSON (2 :: Int))])
              }
      left <> right `shouldBe` expected

    it "concatenates two texts for the same key" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("k", toJSON ("a" :: Text))]))
              (Just (info [("k", toJSON ("b" :: Text))]))
      merged `shouldBe` Just (info [("k", toJSON ("ab" :: Text))])

    it "adds two integers for the same key" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("n", toJSON (1 :: Int))]))
              (Just (info [("n", toJSON (2 :: Int))]))
      merged `shouldBe` Just (info [("n", toJSON (3 :: Int))])

    it "takes the right value for a key outside the special cases" $ do
      let merged =
            mergeGenerationInfo
              (Just (info [("k", toJSON ("a" :: Text))]))
              (Just (info [("k", toJSON True)]))
      merged `shouldBe` Just (info [("k", toJSON True)])

    it "gives Nothing when both information maps are absent" $ do
      mergeGenerationInfo Nothing Nothing `shouldBe` Nothing

  describe "LangChain.Core.Outputs.ChatGeneration" $ do
    it "gives foo for a text content" $ do
      textOf (TextContent "foo") `shouldBe` "foo"

    it "gives foo for a list holding one string" $ do
      textOf (BlockContent ["foo"]) `shouldBe` "foo"

    it "gives foobar for two string elements" $ do
      textOf (BlockContent ["foo", "bar"]) `shouldBe` "foobar"

    it "gives foo for a typed text block" $ do
      textOf (BlockContent [block [("text", "foo"), ("type", "text")]])
        `shouldBe` "foo"

    it "gives foobar for a text, reasoning and text content" $ do
      let content =
            BlockContent
              [ block [("type", "text"), ("text", "foo")]
              , block [("type", "reasoning"), ("reasoning", "...")]
              , block [("type", "text"), ("text", "bar")]
              ]
      textOf content `shouldBe` "foobar"

    it "gives foo for a legacy text block without a type" $ do
      textOf (BlockContent [block [("text", "foo")]]) `shouldBe` "foo"

    it "gives foobar for a legacy text block and a string" $ do
      textOf (BlockContent [block [("text", "foo")], "bar"]) `shouldBe` "foobar"

    it "gives the empty string for an empty content list" $ do
      textOf (BlockContent []) `shouldBe` ""

    it "gives the empty string for a tool_use block" $ do
      let content =
            BlockContent
              [object [("type" .= ("tool_use" :: Text)), ("tool_use" .= object [])]]
      textOf content `shouldBe` ""

    it "keeps the generation info" $ do
      let generationInfo = info [("finish_reason", toJSON ("stop" :: Text))]
          generation = chatGeneration (assistant (TextContent "foo")) (Just generationInfo)
      chatGenerationInfo generation `shouldBe` Just generationInfo

-- | Build a generation information map from key and value pairs.
info :: [(Text, Value)] -> Map Text Value
info = Map.fromList

-- | Build an assistant message with the given content.
assistant :: Content -> Message
assistant = AI . aiMessage

-- | The text a chat generation derives from the given content.
textOf :: Content -> Text
textOf content = chatGenerationText (chatGeneration (assistant content) Nothing)

-- | Build one JSON block from key and value pairs.
block :: [(Text, Text)] -> Value
block = object . map (\(key, value) -> fromText key .= value)
