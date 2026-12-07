module LangChain.Core.OutputsSpec (spec) where

import Data.Aeson (Value, toJSON)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Outputs.Generation
  ( GenerationChunk (..)
  , mergeGenerationInfo
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the plain generation result types and their concatenation.
spec :: Spec
spec = describe "LangChain.Core.Outputs.Generation" $ do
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

-- | Build a generation information map from key and value pairs.
info :: [(Text, Value)] -> Map Text Value
info = Map.fromList
