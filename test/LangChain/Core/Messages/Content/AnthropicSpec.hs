module LangChain.Core.Messages.Content.AnthropicSpec (spec) where

import Data.Aeson (Value (..), object, (.=), decode, encode, ToJSON)
import Data.Aeson.KeyMap (KeyMap, fromList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , TextContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  , ServerToolStatus (..)
  )
import LangChain.Core.Messages.Content.Anthropic
  ( anthropicTranslator
  )
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A JSON array value built from a Haskell list. Avoids the `Array`
-- type/constructor clash in this module, where `Array [..]` otherwise
-- resolves to the `Data.Aeson` type synonym instead of the constructor.
arr :: ToJSON a => a -> Value
arr x = case decode (encode x) of
  Just v -> v
  Nothing -> error "arr: expected valid JSON"

-- | The whole-message view of an array of blocks.
wholeView :: Value -> [Value] -> [Value] -> Map Text Value -> MessageView
wholeView content toolCalls chunks metadata =
  MessageView
      { viewContent = content
      , viewToolCalls = toolCalls
      , viewToolCallChunks = chunks
      , viewInvalidToolCalls = []
      , viewAdditionalKwargs = Map.empty
      , viewResponseMetadata = Map.empty
      , viewChunkPosition = Nothing
      , viewIsChunk = False
      }
      { viewResponseMetadata = metadata
      }

-- | The chunk view of a content and its tool-call fragments.
chunkView :: Value -> [Value] -> [Value] -> Map Text Value -> MessageView
chunkView content toolCalls chunks metadata =
  MessageView
      { viewContent = content
      , viewToolCalls = toolCalls
      , viewToolCallChunks = chunks
      , viewInvalidToolCalls = []
      , viewAdditionalKwargs = Map.empty
      , viewResponseMetadata = Map.empty
      , viewChunkPosition = Just ChunkPositionFirst
      , viewIsChunk = True
      }
      { viewResponseMetadata = metadata
      }

spec :: Spec
spec =
  describe "the Anthropic translator" $ do
    describe "the plain-text content" $ do
      it "gives a non-empty text content one plain-text block" $ do
        let view = wholeView (String "Hello world") [] [] Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ TextBlock
                TextContentBlock
                  { textBlockText = "Hello world"
                  , textBlockAnnotations = []
                  , textBlockId = Nothing
                  , textBlockIndex = Nothing
                  , textBlockExtras = Map.empty
                  }
            ]

      it "answers no blocks for an empty text content" $ do
        let view = wholeView (String "") [] [] Map.empty
            result = translateMessage anthropicTranslator view
        result `shouldBe` Just []

    describe "the text blocks" $ do
      it "gives a text item one text block with its citations" $ do
        let citation =
              object
                [ "title" .= ("Document Title" :: Text)
                , "start_index" .= (0 :: Int)
                , "end_index" .= (5 :: Int)
                , "cited_text" .= ("cited text" :: Text)
                , "location" .= object ["page" .= (1 :: Int)]
                ]
            view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("text" :: Text)
                    , "text" .= ("Main header" :: Text)
                    , "citations" .= arr [citation]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ TextBlock
                TextContentBlock
                  { textBlockText = "Main header"
                  , textBlockAnnotations =
                      [ CitationAnnotation
                          Citation
                            { citationId = Nothing
                            , citationUrl = Nothing
                            , citationTitle = Just "Document Title"
                            , citationStartIndex = Just 0
                            , citationEndIndex = Just 5
                            , citationCitedText = Just "cited text"
                            , citationExtras =
                                Map.fromList [("location", object ["page" .= (1 :: Int)])]
                            }
                          ]
                  , textBlockId = Nothing
                  , textBlockIndex = Nothing
                  , textBlockExtras = Map.empty
                  }
            ]

      it "keeps a text item without citations no annotations" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("text" :: Text)
                    , "text" .= ("Plain" :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ TextBlock
                TextContentBlock
                  { textBlockText = "Plain"
                  , textBlockAnnotations = []
                  , textBlockId = Nothing
                  , textBlockIndex = Nothing
                  , textBlockExtras = Map.empty
                  }
            ]

    describe "the reasoning blocks" $
      it "gives a thinking item a reasoning block with the signature extra" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("thinking" :: Text)
                    , "thinking" .= ("reasoning text" :: Text)
                    , "signature" .= ("sig_1" :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ReasoningBlock
                ReasoningContentBlock
                  { reasoningBlockReasoning = Just "reasoning text"
                  , reasoningBlockId = Nothing
                  , reasoningBlockIndex = Nothing
                  , reasoningBlockExtras = Map.fromList [("signature", String "sig_1")]
                  , reasoningBlockUnknownFields = Map.empty
                  }
            ]

    describe "the refusal blocks" $ do
      it "gives a refusal item a refusal block of its text" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("refusal" :: Text)
                    , "refusal" .= ("I cannot help with that." :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ RefusalBlock
                RefusalContentBlock
                  { refusalBlockRefusal = "I cannot help with that."
                  , refusalBlockId = Nothing
                  , refusalBlockIndex = Nothing
                  , refusalBlockExtras = Map.empty
                  , refusalBlockUnknownFields = Map.empty
                  }
            ]

    describe "the tool-call blocks" $ do
      it "gives a tool_use item a tool-call block with its arguments" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("tool_use" :: Text)
                    , "id" .= ("call_1" :: Text)
                    , "name" .= ("get_weather" :: Text)
                    , "input" .= object ["city" .= ("Nassau" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ToolCallBlock
                ToolCallContentBlock
                  { toolCallBlockId = Just "call_1"
                  , toolCallBlockName = "get_weather"
                  , toolCallBlockArgs = object ["city" .= ("Nassau" :: Text)]
                  , toolCallBlockIndex = Nothing
                  , toolCallBlockExtras = Map.empty
                  , toolCallBlockUnknownFields = Map.empty
                  }
            ]

      it "renames the code_execution server tool to code_interpreter" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("server_tool_use" :: Text)
                    , "id" .= ("call_s1" :: Text)
                    , "name" .= ("code_execution" :: Text)
                    , "input" .= object ["code" .= ("print(\"hi\")" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolCallBlock
                ServerToolCallContentBlock
                  { serverToolCallBlockId = "call_s1"
                  , serverToolCallBlockName = "code_interpreter"
                  , serverToolCallBlockArgs =
                      object ["code" .= ("print(\"hi\")" :: Text)]
                  , serverToolCallBlockIndex = Nothing
                  , serverToolCallBlockExtras = Map.empty
                  , serverToolCallBlockUnknownFields = Map.empty
                  }
            ]

      it "keeps the name of a non-code_execution server tool" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("server_tool_use" :: Text)
                    , "id" .= ("call_s2" :: Text)
                    , "name" .= ("web_search" :: Text)
                    , "input" .= object []
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolCallBlock
                ServerToolCallContentBlock
                  { serverToolCallBlockId = "call_s2"
                  , serverToolCallBlockName = "web_search"
                  , serverToolCallBlockArgs = object []
                  , serverToolCallBlockIndex = Nothing
                  , serverToolCallBlockExtras = Map.empty
                  , serverToolCallBlockUnknownFields = Map.empty
                  }
            ]

      it "gives an mcp_tool_use item a remote_mcp call with the tool name extra" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("mcp_tool_use" :: Text)
                    , "id" .= ("call_m1" :: Text)
                    , "name" .= ("my_mcp_tool" :: Text)
                    , "input" .= object ["arg" .= ("x" :: Text)]
                    , "index" .= (0 :: Int)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolCallBlock
                ServerToolCallContentBlock
                  { serverToolCallBlockId = "call_m1"
                  , serverToolCallBlockName = "remote_mcp"
                  , serverToolCallBlockArgs = object ["arg" .= ("x" :: Text)]
                  , serverToolCallBlockIndex = Just (BlockIndexInt 0)
                  , serverToolCallBlockExtras =
                      Map.fromList [("tool_name", String "my_mcp_tool")]
                  , serverToolCallBlockUnknownFields = Map.empty
                  }
            ]

    describe "the tool-call chunks" $ do
      it "gives an input_json_delta a tool-call chunk block" $ do
        let fragment =
              object
                [ "type" .= ("input_json_delta" :: Text)
                , "partial_json" .= ("{\"city\": \"Nassau\"}" :: Text)
                , "index" .= (1 :: Int)
                ]
            view = chunkView (String "") [] [fragment] Map.empty
            result = translateChunk anthropicTranslator view
        result
          `shouldBe` Just
            [ ToolCallChunkBlock
                ToolCallChunkContentBlock
                  { toolCallChunkBlockId = Nothing
                  , toolCallChunkBlockName = Nothing
                  , toolCallChunkBlockArgs = Just "{\"city\": \"Nassau\"}"
                  , toolCallChunkBlockIndex = Just (BlockIndexInt 1)
                  , toolCallChunkBlockExtras =
                      Map.fromList [("partial_json", String "{\"city\": \"Nassau\"}")]
                  , toolCallChunkBlockUnknownFields = Map.empty
                  }
            ]

      it "streams an isolated tool-call fragment as a chunk block" $ do
        let fragment =
              object
                [ "id" .= ("tc_1" :: Text)
                , "name" .= ("my_tool" :: Text)
                , "args" .= ("{\"x\": 1}" :: Text)
                , "index" .= (0 :: Int)
                , "type" .= ("tool_call_chunk" :: Text)
                ]
            view = chunkView (String "") [] [fragment] Map.empty
            result = translateChunk anthropicTranslator view
        result
          `shouldBe` Just
            [ ToolCallChunkBlock
                ToolCallChunkContentBlock
                  { toolCallChunkBlockId = Just "tc_1"
                  , toolCallChunkBlockName = Just "my_tool"
                  , toolCallChunkBlockArgs = Just "{\"x\": 1}"
                  , toolCallChunkBlockIndex = Just (BlockIndexInt 0)
                  , toolCallChunkBlockExtras =
                      Map.fromList [("args", String "{\"x\": 1}")]
                  , toolCallChunkBlockUnknownFields = Map.empty
                  }
            ]

    describe "the tool results" $ do
      it "gives an anthropic tool result an error status from is_error" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("anthropic.tool_result" :: Text)
                    , "tool_use_id" .= ("call_1" :: Text)
                    , "content" .= object ["text" .= ("result text" :: Text)]
                    , "is_error" .= (True :: Bool)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolResultBlock
                ServerToolResultContentBlock
                  { serverToolResultBlockId = Nothing
                  , serverToolResultBlockToolCallId = "call_1"
                  , serverToolResultBlockStatus = ServerToolStatusError
                  , serverToolResultBlockOutput =
                      Just (object ["text" .= ("result text" :: Text)])
                  , serverToolResultBlockIndex = Nothing
                  , serverToolResultBlockExtras =
                      Map.fromList [("block_type", String "anthropic.tool_result")]
                  , serverToolResultBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a tool result an error status from the error code" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("bedrock.tool_result" :: Text)
                    , "tool_use_id" .= ("call_2" :: Text)
                    , "content" .= String ""
                    , "error_code" .= ("bad_request" :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolResultBlock
                ServerToolResultContentBlock
                  { serverToolResultBlockId = Nothing
                  , serverToolResultBlockToolCallId = "call_2"
                  , serverToolResultBlockStatus = ServerToolStatusError
                  , serverToolResultBlockOutput = Nothing
                  , serverToolResultBlockIndex = Nothing
                  , serverToolResultBlockExtras =
                      Map.fromList [("block_type", String "bedrock.tool_result")]
                  , serverToolResultBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a successful tool result the success status" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("anthropic.tool_result" :: Text)
                    , "tool_use_id" .= ("call_3" :: Text)
                    , "content" .= String "ok"
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ServerToolResultBlock
                ServerToolResultContentBlock
                  { serverToolResultBlockId = Nothing
                  , serverToolResultBlockToolCallId = "call_3"
                  , serverToolResultBlockStatus = ServerToolStatusSuccess
                  , serverToolResultBlockOutput = Just (String "ok")
                  , serverToolResultBlockIndex = Nothing
                  , serverToolResultBlockExtras =
                      Map.fromList [("block_type", String "anthropic.tool_result")]
                  , serverToolResultBlockUnknownFields = Map.empty
                  }
            ]

    describe "the document blocks" $ do
      it "gives a base64 document a file block" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("document" :: Text)
                    , "source"
                        .= object
                          [ "data" .= ("ZGF0YQ==" :: Text)
                          , "media_type" .= ("text/plain" :: Text)
                          ]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ FileBlock
                FileContentBlock
                  { fileBlockFileId = Nothing
                  , fileBlockMimeType = Just "text/plain"
                  , fileBlockUrl = Nothing
                  , fileBlockBase64 = Just "ZGF0YQ=="
                  , fileBlockId = Nothing
                  , fileBlockIndex = Nothing
                  , fileBlockExtras = Map.empty
                  , fileBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a url document a file block of the url" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("document" :: Text)
                    , "source" .= object ["url" .= ("https://example.com/doc.pdf" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ FileBlock
                FileContentBlock
                  { fileBlockFileId = Nothing
                  , fileBlockMimeType = Nothing
                  , fileBlockUrl = Just "https://example.com/doc.pdf"
                  , fileBlockBase64 = Nothing
                  , fileBlockId = Nothing
                  , fileBlockIndex = Nothing
                  , fileBlockExtras = Map.empty
                  , fileBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a file_id document a file block of the file identifier" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("document" :: Text)
                    , "source" .= object ["file_id" .= ("abc123" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ FileBlock
                FileContentBlock
                  { fileBlockFileId = Just "abc123"
                  , fileBlockMimeType = Nothing
                  , fileBlockUrl = Nothing
                  , fileBlockBase64 = Nothing
                  , fileBlockId = Nothing
                  , fileBlockIndex = Nothing
                  , fileBlockExtras = Map.empty
                  , fileBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a text document a plain-text block" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("document" :: Text)
                    , "source" .= object ["data" .= ("Doc content" :: Text)]
                    , "title" .= ("My Doc" :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ TextPlainBlock
                PlainTextContentBlock
                  { plainTextBlockText = Just "Doc content"
                  , plainTextBlockTitle = Just "My Doc"
                  , plainTextBlockContext = Nothing
                  , plainTextBlockFileId = Nothing
                  , plainTextBlockUrl = Nothing
                  , plainTextBlockBase64 = Nothing
                  , plainTextBlockId = Nothing
                  , plainTextBlockIndex = Nothing
                  , plainTextBlockExtras = Map.empty
                  , plainTextBlockUnknownFields = Map.empty
                  }
            ]

    describe "the image blocks" $ do
      it "gives a base64 image an image block of the base64 data" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("image" :: Text)
                    , "source"
                        .= object
                          [ "data" .= ("aW1hZ2U=" :: Text)
                          , "media_type" .= ("image/png" :: Text)
                          ]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ImageBlock
                ImageContentBlock
                  { imageBlockFileId = Nothing
                  , imageBlockMimeType = Just "image/png"
                  , imageBlockUrl = Nothing
                  , imageBlockBase64 = Just "aW1hZ2U="
                  , imageBlockId = Nothing
                  , imageBlockIndex = Nothing
                  , imageBlockExtras = Map.empty
                  , imageBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a url image an image block of the url" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("image" :: Text)
                    , "source" .= object ["url" .= ("https://example.com/img.png" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ImageBlock
                ImageContentBlock
                  { imageBlockFileId = Nothing
                  , imageBlockMimeType = Nothing
                  , imageBlockUrl = Just "https://example.com/img.png"
                  , imageBlockBase64 = Nothing
                  , imageBlockId = Nothing
                  , imageBlockIndex = Nothing
                  , imageBlockExtras = Map.empty
                  , imageBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a file_id image an image block of the file identifier" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("image" :: Text)
                    , "source" .= object ["file_id" .= ("img_ref" :: Text)]
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ ImageBlock
                ImageContentBlock
                  { imageBlockFileId = Just "img_ref"
                  , imageBlockMimeType = Nothing
                  , imageBlockUrl = Nothing
                  , imageBlockBase64 = Nothing
                  , imageBlockId = Nothing
                  , imageBlockIndex = Nothing
                  , imageBlockExtras = Map.empty
                  , imageBlockUnknownFields = Map.empty
                  }
            ]

    describe "the non-standard blocks" $ do
      it "keeps an unknown block typed non-standard" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("weird_block" :: Text)
                    , "foo" .= ("bar" :: Text)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        case result of
          Just [NonStandardBlock block] -> do
            nonStandardBlockTyped block `shouldBe` True
            nonStandardBlockValue block
              `shouldBe` object
                [ "type" .= ("weird_block" :: Text)
                , "foo" .= ("bar" :: Text)
                ]
            nonStandardBlockId block `shouldBe` Nothing
            nonStandardBlockIndex block `shouldBe` Nothing
          other -> expectationFailure ("expected one non-standard block, got " <> show other)

      it "lifts the item index of a non-standard block" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("weird_block" :: Text)
                    , "foo" .= ("bar" :: Text)
                    , "index" .= (3 :: Int)
                    ]
                ])
                []
                []
                Map.empty
            result = translateMessage anthropicTranslator view
        case result of
          Just [NonStandardBlock block] ->
            nonStandardBlockIndex block `shouldBe` Just (BlockIndexInt 3)
          other -> expectationFailure ("expected one non-standard block, got " <> show other)

    describe "the stop-refusal rule" $ do
      it "appends a refusal block for the refusal stop reason" $ do
        let view =
              wholeView (String "") [] []
                ( Map.fromList
                    [ ("stop_reason", String "refusal")
                    , ("stop_details", Object
                        ( fromList
                            [ ("explanation", String "I'm sorry.")
                            , ("category", String "severe")
                            ]
                            :: KeyMap Value))
                    ]
                )
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ RefusalBlock
                RefusalContentBlock
                  { refusalBlockRefusal = "I'm sorry."
                  , refusalBlockId = Nothing
                  , refusalBlockIndex = Nothing
                  , refusalBlockExtras =
                      Map.fromList [("category", String "severe")]
                  , refusalBlockUnknownFields = Map.empty
                  }
            ]

      it "does not append a refusal block when the content already has one" $ do
        let view =
              wholeView
                (arr
                  [ object
                    [ "type" .= ("refusal" :: Text)
                    , "refusal" .= ("Already refused." :: Text)
                    ]
                ])
                []
                []
                ( Map.fromList [("stop_reason", String "refusal")] )
            result = translateMessage anthropicTranslator view
        result
          `shouldBe` Just
            [ RefusalBlock
                RefusalContentBlock
                  { refusalBlockRefusal = "Already refused."
                  , refusalBlockId = Nothing
                  , refusalBlockIndex = Nothing
                  , refusalBlockExtras = Map.empty
                  , refusalBlockUnknownFields = Map.empty
                  }
            ]
