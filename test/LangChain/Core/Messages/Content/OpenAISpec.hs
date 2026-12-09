module LangChain.Core.Messages.Content.OpenAISpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , RefusalContentBlock (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.OpenAI (openAITranslator)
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

    it "chunk translation yields the same blocks as whole message translation" $ do
      let view =
            (mkView (String "Hello") [] [] Map.empty)
              { viewChunkPosition = Just ChunkPositionFirst
              , viewIsChunk = True
              }
      translateChunk openAITranslator view
        `shouldBe` translateMessage openAITranslator view
