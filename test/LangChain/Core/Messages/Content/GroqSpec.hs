module LangChain.Core.Messages.Content.GroqSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , ReasoningContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  )
import LangChain.Core.Messages.Content.Groq (groqTranslator)
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The view of a whole Groq message with the given content, additional
-- arguments and tool calls.
mkView :: Value -> Map Text Value -> [Value] -> MessageView
mkView content additionalKwargs toolCalls =
  MessageView
    { viewContent = content
    , viewToolCalls = toolCalls
    , viewToolCallChunks = []
    , viewInvalidToolCalls = []
    , viewAdditionalKwargs = additionalKwargs
    , viewResponseMetadata = Map.empty
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

-- | A view whose additional arguments hold the given executed tools.
executedToolsView :: Value -> [Value] -> MessageView
executedToolsView content tools =
  mkView
    content
    (Map.fromList [("executed_tools", toJSON tools)])
    []

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.Groq" $ do
    it "emits reasoning before the text" $ do
      let view =
            mkView
              (String "Final answer")
              ( Map.fromList
                  [ ("reasoning_content", String "Let me think about this...")
                  ]
              )
              []
      translateMessage groqTranslator view
        `shouldBe` Just
          [ ReasoningBlock
              ( ReasoningContentBlock
                  (Just "Let me think about this...")
                  Nothing
                  Nothing
                  Map.empty
                  Map.empty
              )
          , TextBlock
              ( TextContentBlock
                  "Final answer"
                  []
                  Nothing
                  Nothing
                  Map.empty
              )
          ]

    it "maps an executed python tool to code_interpreter call and result" $ do
      let executedTool =
            object
              [ "type" .= ("python" :: Text)
              , "arguments" .= ("{\"code\": \"print(\\\"hello\\\")\"}" :: Text)
              , "output" .= ("hello\n" :: Text)
              ]
          view = executedToolsView (String "") [executedTool]
      translateMessage groqTranslator view
        `shouldBe` Just
          [ ServerToolCallBlock
              ( ServerToolCallContentBlock
                  "0"
                  "code_interpreter"
                  (object ["code" .= ("print(\"hello\")" :: Text)])
                  Nothing
                  Map.empty
                  Map.empty
              )
          , ServerToolResultBlock
              ( ServerToolResultContentBlock
                  Nothing
                  "0"
                  ServerToolStatusSuccess
                  (Just (String "hello\n"))
                  Nothing
                  Map.empty
                  Map.empty
              )
          ]

    it "extracts code from a single unescaped code string" $ do
      let executedTool =
            object
              [ "type" .= ("python" :: Text)
              , "arguments" .= ("{\"code\": \"print(\"hello\")\"}" :: Text)
              , "output" .= ("hello\n" :: Text)
              ]
          view = executedToolsView (String "") [executedTool]
      translateMessage groqTranslator view
        `shouldBe` Just
          [ ServerToolCallBlock
              ( ServerToolCallContentBlock
                  "0"
                  "code_interpreter"
                  (object ["code" .= ("print(\"hello\")" :: Text)])
                  Nothing
                  Map.empty
                  Map.empty
              )
          , ServerToolResultBlock
              ( ServerToolResultContentBlock
                  Nothing
                  "0"
                  ServerToolStatusSuccess
                  (Just (String "hello\n"))
                  Nothing
                  Map.empty
                  Map.empty
              )
          ]

    it "skips an executed tool whose arguments are unreadable" $ do
      let executedTool =
            object
              [ "type" .= ("python" :: Text)
              , "arguments" .= ("not a code object" :: Text)
              , "output" .= ("ignored" :: Text)
              ]
          view = executedToolsView (String "") [executedTool]
      translateMessage groqTranslator view `shouldBe` Just []
