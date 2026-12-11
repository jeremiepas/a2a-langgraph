module LangChain.Core.Messages.Content.BedrockSpec (spec) where

import Data.Aeson (Value (..), object, (.=), decode, encode, ToJSON)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( BlockIndex (..)
  , ContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.Bedrock (bedrockTranslator)
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A JSON array value built from a Haskell list. Avoids the `Array`
-- type/constructor clash in this module, where `Array [..]` otherwise
-- resolves to the `Data.Aeson` type synonym instead of the constructor.
arr :: ToJSON a => a -> Value
arr x = case decode (encode x) of
  Just v -> v
  Nothing -> error "arr: expected valid JSON"

-- | The view of a whole Bedrock message with the given fields.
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

-- | The view of a Bedrock message whose model is a Claude model.
claudeView :: Value -> [Value] -> [Value] -> MessageView
claudeView content toolCalls chunks =
  (mkView content toolCalls chunks Map.empty)
    { viewResponseMetadata =
        Map.fromList [("model_name", String "anthropic.claude-3-5-sonnet")]
    }

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.Bedrock" $ do
    it "adds the tool calls that live outside the content" $ do
      let toolUse =
            object
              [ "type" .= ("tool_use" :: Text)
              , "id" .= ("abc_123" :: Text)
              , "name" .= ("my_tool" :: Text)
              , "input" .= object []
              ]
          outerCall =
            object
              [ "id" .= ("abc_234" :: Text)
              , "name" .= ("another_tool" :: Text)
              , "args" .= object ["x" .= ("1" :: Text)]
              , "type" .= ("tool_call" :: Text)
              ]
      translateMessage bedrockTranslator (claudeView (arr [toolUse]) [outerCall] [])
        `shouldBe` Just
          [ ToolCallBlock
              ( ToolCallContentBlock
                  (Just "abc_123")
                  "my_tool"
                  (object [])
                  Nothing
                  Map.empty
                  Map.empty
              )
          , ToolCallBlock
              ( ToolCallContentBlock
                  (Just "abc_234")
                  "another_tool"
                  (object ["x" .= ("1" :: Text)])
                  Nothing
                  Map.empty
                  Map.empty
              )
          ]

    it "declines a message of a non-Claude Bedrock model" $ do
      let view =
            (mkView (String "Hello") [] [] Map.empty)
              { viewResponseMetadata =
                  Map.fromList
                    [("model_name", String "amazon.titan-text-express-v1")]
              }
      translateMessage bedrockTranslator view `shouldBe` Nothing

    it "answers the empty list for an empty metadata chunk" $ do
      let view =
            (mkView (String "") [] [] Map.empty)
              { viewIsChunk = True
              , viewChunkPosition = Just ChunkPositionFirst
              }
      translateChunk bedrockTranslator view `shouldBe` Just []

    it "appends the tool-call chunks of an isolated chunk" $ do
      let fragment =
            object
              [ "id" .= ("tc_1" :: Text)
              , "name" .= ("my_tool" :: Text)
              , "args" .= ("{\"x\": 1}" :: Text)
              , "index" .= (0 :: Int)
              , "type" .= ("tool_call_chunk" :: Text)
              ]
          view =
            ( mkView
                (String "")
                []
                [fragment]
                (Map.fromList [("stop_reason", String "tool_use")])
            )
              { viewIsChunk = True
              , viewChunkPosition = Just ChunkPositionFirst
              }
      translateChunk bedrockTranslator view
        `shouldBe` Just
          [ ToolCallChunkBlock
              ( ToolCallChunkContentBlock
                  (Just "tc_1")
                  (Just "my_tool")
                  (Just "{\"x\": 1}")
                  (Just (BlockIndexInt 0))
                  Map.empty
                  Map.empty
              )
          ]
