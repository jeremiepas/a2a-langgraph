module LangChain.Core.Messages.AISpec (spec) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Messages.AI
  ( UsageMetadata (..)
  , usageMetadataFromJson
  , usageMetadataToJson
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.AI" $ do
  describe "UsageMetadata JSON" $ do
    it "reads 350/240/590 with cache read 100 and reasoning 200" $ do
      let input = usageWithDetails
          expected =
            UsageMetadata
              { usageInputTokens = 350
              , usageOutputTokens = 240
              , usageTotalTokens = 590
              , usageInputTokenDetails =
                  Map.fromList
                    [ ("audio", 10)
                    , ("cache_creation", 200)
                    , ("cache_read", 100)
                    ]
              , usageOutputTokenDetails =
                  Map.fromList
                    [ ("audio", 10)
                    , ("reasoning", 200)
                    ]
              }
      usageMetadataFromJson input `shouldBe` Right expected
      usageMetadataToJson expected `shouldBe` input

    it "reads 1/2/3 with absent input and output details" $ do
      let input =
            object
              [ "input_tokens" .= (1 :: Int)
              , "output_tokens" .= (2 :: Int)
              , "total_tokens" .= (3 :: Int)
              ]
          expected =
            UsageMetadata
              { usageInputTokens = 1
              , usageOutputTokens = 2
              , usageTotalTokens = 3
              , usageInputTokenDetails = Map.empty
              , usageOutputTokenDetails = Map.empty
              }
      usageMetadataFromJson input `shouldBe` Right expected
      usageMetadataToJson expected `shouldBe` input

-- | The usage example of the spec, with both detail objects.
usageWithDetails :: Value
usageWithDetails =
  object
    [ "input_tokens" .= (350 :: Int)
    , "output_tokens" .= (240 :: Int)
    , "total_tokens" .= (590 :: Int)
    , "input_token_details"
        .= object
          [ "audio" .= (10 :: Int)
          , "cache_creation" .= (200 :: Int)
          , "cache_read" .= (100 :: Int)
          ]
    , "output_token_details"
        .= object
          [ "audio" .= (10 :: Int)
          , "reasoning" .= (200 :: Int)
          ]
    ]
