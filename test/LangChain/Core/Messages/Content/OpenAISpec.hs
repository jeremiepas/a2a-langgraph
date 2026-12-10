module LangChain.Core.Messages.Content.OpenAISpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( BlockIndex (..)
  , ContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.OpenAI
  ( openAITranslator
  , reasoningSummaryIndex
  , splitResponsesReasoning
  )
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The MessageView of the test with the given fields. This is the view
-- passed to the translator for the tests.
mkView :: Value -> [Value] -> [Value] -> Map Text Value -> MessageView
mkView content toolCalls chunks additionalKwargs =
  MessageView
    { viewContent = content
    , viewToolCalls = toolCalls
    , viewToolCallChunks = chunks
    , viewInvalidToolCalls = []
    , viewAdditionalKwargs = additionalKwargs
    , viewResponseMetadata = Map.empty
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.OpenAI" $ do
    it "translates a non-empty string content into one text block" $
      translateMessage openAITranslator (mkView (String "Hello") [] [] Map.empty)
        `shouldBe` Just
          [ TextBlock
              ( TextContentBlock
                  "Hello"
                  []
                  Nothing
                  Nothing
                  Map.empty
              )
          ]

    it "translates an empty string content into no blocks" $
      translateMessage openAITranslator (mkView (String "") [] [] Map.empty)
        `shouldBe` Just []

    it "translates the message tool calls" $ do
      let args = object ["location" .= ("San Francisco" :: Text)]
          call =
            object
              [ "name" .= ("get_weather" :: Text)
              , "id" .= ("call_1" :: Text)
              , "args" .= args
              ]
      translateMessage openAITranslator (mkView (String "") [call] [] Map.empty)
        `shouldBe` Just
          [ ToolCallBlock
              ( ToolCallContentBlock
                  (Just "call_1")
                  "get_weather"
                  args
                  Nothing
                  Map.empty
                  Map.empty
              )
          ]

    it "translates the refusal of the additional arguments" $
      translateMessage
        openAITranslator
        (mkView (String "") [] [] (Map.fromList [("refusal", String "blocked")]))
        `shouldBe` Just
          [ RefusalBlock
              ( RefusalContentBlock
                  "blocked"
                  Nothing
                  Nothing
                  Map.empty
                  Map.empty
              )
          ]

    it "splits a reasoning item into one block per summary part" $ do
      let item =
            object
              [ "type" .= ("reasoning" :: Text)
              , "id" .= ("rs_1" :: Text)
              , "index" .= (1 :: Int)
              , "summary"
                  .= [ object ["type" .= ("summary_text" :: Text), "text" .= ("foo bar" :: Text)]
                     , object ["type" .= ("summary_text" :: Text), "text" .= ("baz" :: Text)]
                     ]
              ]
          texts = [reasoningBlockReasoning r | ReasoningBlock r <- splitResponsesReasoning item]
      texts `shouldBe` [Just "foo bar", Just "baz"]

    it "yields one block for an empty summary" $ do
      let item = object ["type" .= ("reasoning" :: Text), "id" .= ("rs_1" :: Text), "summary" .= ([] :: [Value])]
      length (splitResponsesReasoning item) `shouldBe` 1

    it "mints lc_rs_315f30 for index 1 with summary part 0 and lc_rs_305f30 for index 0" $ do
      reasoningSummaryIndex (BlockIndexInt 1) 0 `shouldBe` "lc_rs_315f30"
      reasoningSummaryIndex (BlockIndexInt 0) 0 `shouldBe` "lc_rs_305f30"
      let item =
            object
              [ "type" .= ("reasoning" :: Text)
              , "index" .= (1 :: Int)
              , "summary" .= [object ["text" .= ("a" :: Text), "index" .= (0 :: Int)]]
              ]
      [reasoningBlockIndex r | ReasoningBlock r <- splitResponsesReasoning item]
        `shouldBe` [Just (BlockIndexText "lc_rs_315f30")]

    it "chunk translation yields the same blocks as whole message translation" $ do
      let view =
            (mkView (String "Hello") [] [] Map.empty)
              { viewChunkPosition = Just ChunkPositionFirst
              , viewIsChunk = True
              }
      translateChunk openAITranslator view
        `shouldBe` translateMessage openAITranslator view
