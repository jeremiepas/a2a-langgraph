module LangChain.Core.Messages.Content.OpenAISpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , ContentError (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  , contentBlockToValue
  )
import LangChain.Core.Messages.Content.OpenAI
  ( OpenAIApi (..)
  , chatCompletionsBlocks
  , convertToOpenAIDataBlock
  , convertToOpenAIImageBlock
  , responsesBlocks
  , openAITranslator
  , convertFromResponses
  , convertFromResponsesMessage
  , convertFromV03
  , reasoningSummaryIndex
  , splitResponsesReasoning
  )
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The JSON type name of an annotation.
annotationKind :: Annotation -> Text
annotationKind (CitationAnnotation _) = "citation"
annotationKind (NonStandardAnnotation _) = "non_standard_annotation"

-- | The JSON type name of a block.
blockKind :: ContentBlock -> Maybe Value
blockKind block = case contentBlockToValue block of
  Object o -> KeyMap.lookup "type" o
  _ -> Nothing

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

    it "translates a Responses list with reasoning, annotated text and an image" $ do
      let items =
            [ object ["type" .= ("reasoning" :: Text), "id" .= ("rs_1" :: Text), "summary" .= ([] :: [Value])]
            , object
                [ "type" .= ("text" :: Text)
                , "text" .= ("world" :: Text)
                , "index" .= (2 :: Int)
                , "annotations"
                    .= [ object ["type" .= ("url_citation" :: Text), "url" .= ("https://x.test" :: Text), "title" .= ("T" :: Text), "start_index" .= (0 :: Int), "end_index" .= (5 :: Int), "extra" .= (1 :: Int)]
                       , object ["type" .= ("file_citation" :: Text), "filename" .= ("a.pdf" :: Text)]
                       , object ["type" .= ("container_file_citation" :: Text), "x" .= (1 :: Int)]
                       ]
                ]
            , object ["type" .= ("image_generation_call" :: Text), "id" .= ("ig_1" :: Text), "result" .= ("b64" :: Text), "output_format" .= ("png" :: Text), "status" .= ("completed" :: Text)]
            ]
          blocks = convertFromResponses items
      length blocks `shouldBe` 3
      case blocks of
        [ReasoningBlock _, TextBlock t, ImageBlock i] -> do
          textBlockIndex t `shouldBe` Just (BlockIndexText "lc_txt_2")
          map annotationKind (textBlockAnnotations t) `shouldBe` ["citation", "citation", "non_standard_annotation"]
          case textBlockAnnotations t of
            CitationAnnotation c : _ -> do
              citationUrl c `shouldBe` Just "https://x.test"
              citationStartIndex c `shouldBe` Just 0
              citationEndIndex c `shouldBe` Just 5
              citationExtras c `shouldBe` Map.fromList [("extra", Number 1)]
            _ -> expectationFailure "expected a citation"
          imageBlockBase64 i `shouldBe` Just "b64"
          imageBlockMimeType i `shouldBe` Just "image/png"
          imageBlockId i `shouldBe` Just "ig_1"
        _ -> expectationFailure "unexpected block shapes"

    it "translates server tool calls and results" $ do
      let ws = object ["type" .= ("web_search_call" :: Text), "id" .= ("ws_1" :: Text), "index" .= (3 :: Int), "status" .= ("completed" :: Text), "action" .= object ["type" .= ("search" :: Text), "query" .= ("q" :: Text), "sources" .= [object ["url" .= ("u" :: Text)]]]]
          mcp = object ["type" .= ("mcp_call" :: Text), "id" .= ("m_1" :: Text), "name" .= ("tool" :: Text), "server_label" .= ("srv" :: Text), "arguments" .= ("{\"a\":1}" :: Text), "error" .= ("boom" :: Text)]
          ts = object ["type" .= ("tool_search_output" :: Text), "id" .= ("t_1" :: Text), "execution" .= ("server" :: Text), "tools" .= ([] :: [Value])]
      case convertFromResponses [ws] of
        [ServerToolCallBlock c, ServerToolResultBlock r] -> do
          serverToolCallBlockName c `shouldBe` "web_search"
          serverToolCallBlockIndex c `shouldBe` Just (BlockIndexText "lc_wsc_3")
          serverToolCallBlockArgs c `shouldBe` object ["type" .= ("search" :: Text), "query" .= ("q" :: Text)]
          serverToolResultBlockToolCallId r `shouldBe` "ws_1"
          serverToolResultBlockStatus r `shouldBe` ServerToolStatusSuccess
          serverToolResultBlockIndex r `shouldBe` Just (BlockIndexText "lc_wsr_4")
          serverToolResultBlockOutput r `shouldBe` Just (object ["sources" .= [object ["url" .= ("u" :: Text)]]])
        _ -> expectationFailure "unexpected web search blocks"
      case convertFromResponses [mcp] of
        [ServerToolCallBlock c, ServerToolResultBlock r] -> do
          serverToolCallBlockName c `shouldBe` "remote_mcp"
          serverToolCallBlockArgs c `shouldBe` object ["a" .= (1 :: Int)]
          Map.lookup "tool_name" (serverToolCallBlockExtras c) `shouldBe` Just (String "tool")
          serverToolResultBlockStatus r `shouldBe` ServerToolStatusError
        _ -> expectationFailure "unexpected mcp blocks"
      case convertFromResponses [ts] of
        [ServerToolResultBlock r] -> Map.lookup "name" (serverToolResultBlockExtras r) `shouldBe` Just (String "tool_search")
        _ -> expectationFailure "unexpected tool search blocks"

    it "wraps an unknown item as non-standard with an lc_ns_ index" $ do
      let item = object ["type" .= ("something_else" :: Text), "foo" .= ("bar" :: Text), "index" .= (3 :: Int)]
      case convertFromResponses [item] of
        [NonStandardBlock b] -> do
          nonStandardBlockIndex b `shouldBe` Just (BlockIndexText "lc_ns_3")
          nonStandardBlockValue b `shouldBe` object ["type" .= ("something_else" :: Text), "foo" .= ("bar" :: Text)]
        _ -> expectationFailure "expected one non-standard block"

    it "reorders a v0.3 message into reasoning, text, refusal, tool call and web search" $ do
      let reasoning =
            object
              [ "type" .= ("reasoning" :: Text)
              , "id" .= ("rs_123" :: Text)
              , "summary"
                  .= [ object ["type" .= ("summary_text" :: Text), "text" .= ("summary 1" :: Text)]
                     , object ["type" .= ("summary_text" :: Text), "text" .= ("summary 2" :: Text)]
                     ]
              ]
          webSearchOutput = object ["type" .= ("web_search_call" :: Text), "id" .= ("websearch_123" :: Text), "status" .= ("completed" :: Text)]
          call =
            object
              [ "name" .= ("my_tool" :: Text)
              , "id" .= ("call_abc" :: Text)
              , "args" .= object ["x" .= (3 :: Int)]
              ]
          kwargs =
            Map.fromList
              [ ("reasoning", reasoning)
              , ("tool_outputs", Array (pure webSearchOutput))
              , ("refusal", String "I cannot assist with that.")
              , ("__openai_function_call_ids__", object ["call_abc" .= ("fc_abc" :: Text)])
              ]
          content = Array (pure (object ["type" .= ("text" :: Text), "text" .= ("Hello, world!" :: Text)]))
          view = mkView content [call] [] kwargs
          converted = convertFromV03 (Just "msg_123") view
      Map.keys (viewAdditionalKwargs converted) `shouldBe` ["__openai_function_call_ids__"]
      case convertFromResponsesMessage converted of
        [ ReasoningBlock r1
          , ReasoningBlock r2
          , TextBlock t
          , RefusalBlock f
          , ToolCallBlock c
          , ServerToolCallBlock s
          , ServerToolResultBlock sr
          ] -> do
            map reasoningBlockReasoning [r1, r2] `shouldBe` [Just "summary 1", Just "summary 2"]
            textBlockText t `shouldBe` "Hello, world!"
            textBlockId t `shouldBe` Just "msg_123"
            refusalBlockRefusal f `shouldBe` "I cannot assist with that."
            toolCallBlockId c `shouldBe` Just "call_abc"
            toolCallBlockName c `shouldBe` "my_tool"
            toolCallBlockExtras c `shouldBe` Map.fromList [("item_id", String "fc_abc")]
            serverToolCallBlockName s `shouldBe` "web_search"
            serverToolResultBlockToolCallId sr `shouldBe` "websearch_123"
        other -> expectationFailure ("unexpected blocks: " <> show other)

    it "leaves a message that is not v0.3 unchanged" $ do
      let view = mkView (Array (pure (object ["type" .= ("text" :: Text), "text" .= ("hi" :: Text)]))) [] [] Map.empty
      convertFromV03 (Just "abc") view `shouldBe` view
      convertFromV03 Nothing (mkView (String "hi") [] [] (Map.fromList [("refusal", String "x")]))
        `shouldBe` mkView (String "hi") [] [] (Map.fromList [("refusal", String "x")])

    it "chunk translation yields the same blocks as whole message translation" $ do
      let view =
            (mkView (String "Hello") [] [] Map.empty)
              { viewChunkPosition = Just ChunkPositionFirst
              , viewIsChunk = True
              }
      translateChunk openAITranslator view
        `shouldBe` translateMessage openAITranslator view

    it "gives a chunk at index 0 and a whole message the same block kinds" $ do
      let content = String "Hello"
          kwargs = Map.fromList [("refusal", String "blocked")]
          whole =
            mkView
              content
              [object ["name" .= ("f" :: Text), "id" .= ("c1" :: Text), "args" .= object []]]
              []
              kwargs
          chunk =
            (mkView content [] [object ["name" .= ("f" :: Text), "id" .= ("c1" :: Text), "args" .= ("{" :: Text), "index" .= (0 :: Int)]] kwargs)
              { viewChunkPosition = Just ChunkPositionFirst
              , viewIsChunk = True
              }
          kinds = fmap (map blockKind)
      kinds (translateMessage openAITranslator whole)
        `shouldBe` Just (map (Just . String) ["text", "refusal", "tool_call"])
      kinds (translateChunk openAITranslator chunk)
        `shouldBe` Just (map (Just . String) ["text", "refusal", "tool_call_chunk"])
      -- Without tool calls the two translations agree on every block.
      let plain = mkView content [] [] kwargs
      translateChunk openAITranslator plain { viewChunkPosition = Just ChunkPositionFirst, viewIsChunk = True }
        `shouldBe` translateMessage openAITranslator plain

    it "translates a Responses list the same way as a chunk and as a whole message" $ do
      let content =
            Array
              ( pure
                  ( object
                      [ "type" .= ("text" :: Text)
                      , "text" .= ("hi" :: Text)
                      ]
                  )
              )
          whole = mkView content [] [] Map.empty
          chunk = whole { viewChunkPosition = Just ChunkPositionFirst, viewIsChunk = True }
      fmap (map blockKind) (translateChunk openAITranslator chunk)
        `shouldBe` fmap (map blockKind) (translateMessage openAITranslator whole)

    it "converts a base64 image to image_url with a data URI" $ do
      let block =
            object
              [ "type" .= ("image" :: Text)
              , "base64" .= ("<base64 string>" :: Text)
              , "mime_type" .= ("image/png" :: Text)
              ]
          expected =
            object
              [ "type" .= ("image_url" :: Text)
              , "image_url" .= object ["url" .= ("data:image/png;base64,<base64 string>" :: Text)]
              ]
      convertToOpenAIImageBlock block `shouldBe` Right expected
      convertToOpenAIDataBlock ChatCompletionsApi block `shouldBe` Right expected
      convertToOpenAIDataBlock ResponsesApi block
        `shouldBe` Right
          ( object
              [ "type" .= ("input_image" :: Text)
              , "image_url" .= ("data:image/png;base64,<base64 string>" :: Text)
              ]
          )

    it "rejects a file URL with ContentFileUrlUnsupported" $ do
      let block = object ["type" .= ("file" :: Text), "url" .= ("https://example.com/test.pdf" :: Text)]
      convertToOpenAIDataBlock ChatCompletionsApi block
        `shouldBe` Left (ContentFileUrlUnsupported "OpenAI Chat Completions does not support file URLs.")
      convertToOpenAIDataBlock ResponsesApi block
        `shouldBe` Right
          (object ["type" .= ("input_file" :: Text), "file_url" .= ("https://example.com/test.pdf" :: Text)])

    it "converts base64 files, file ids and audio" $ do
      let pdf =
            object
              [ "type" .= ("file" :: Text)
              , "base64" .= ("QQ==" :: Text)
              , "mime_type" .= ("application/pdf" :: Text)
              , "extras" .= object ["filename" .= ("a.pdf" :: Text)]
              ]
      convertToOpenAIDataBlock ChatCompletionsApi pdf
        `shouldBe` Right
          ( object
              [ "type" .= ("file" :: Text)
              , "file" .= object ["file_data" .= ("data:application/pdf;base64,QQ==" :: Text), "filename" .= ("a.pdf" :: Text)]
              ]
          )
      convertToOpenAIDataBlock ResponsesApi (object ["type" .= ("file" :: Text), "file_id" .= ("f1" :: Text)])
        `shouldBe` Right (object ["type" .= ("input_file" :: Text), "file_id" .= ("f1" :: Text)])
      convertToOpenAIDataBlock
        ChatCompletionsApi
        (object ["type" .= ("audio" :: Text), "base64" .= ("QQ==" :: Text), "mime_type" .= ("audio/wav" :: Text)])
        `shouldBe` Right
          ( object
              [ "type" .= ("input_audio" :: Text)
              , "input_audio" .= object ["data" .= ("QQ==" :: Text), "format" .= ("wav" :: Text)]
              ]
          )

    it "rejects an unsupported block and base64 without a MIME type" $ do
      convertToOpenAIDataBlock ChatCompletionsApi (object ["type" .= ("video" :: Text)])
        `shouldBe` Left (ContentUnsupportedBlock "Block of type video is not supported.")
      convertToOpenAIImageBlock (object ["type" .= ("image" :: Text), "base64" .= ("QQ==" :: Text)])
        `shouldBe` Left (ContentMissingMimeType "mime_type key is required for base64 data.")

    it "builds Chat Completions and Responses request blocks" $ do
      let text =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("hi" :: Text)
              , "annotations" .= ([] :: [Value])
              ]
          reasoning = object ["type" .= ("reasoning" :: Text)]
          image = object ["type" .= ("image" :: Text), "url" .= ("https://example.com/i.png" :: Text)]
      chatCompletionsBlocks [text, reasoning, image]
        `shouldBe` Right
          [ object ["type" .= ("text" :: Text), "text" .= ("hi" :: Text)]
          , object
              [ "type" .= ("image_url" :: Text)
              , "image_url" .= object ["url" .= ("https://example.com/i.png" :: Text)]
              ]
          ]
      responsesBlocks [reasoning, image]
        `shouldBe` Right
          [ reasoning
          , object ["type" .= ("input_image" :: Text), "image_url" .= ("https://example.com/i.png" :: Text)]
          ]
      chatCompletionsBlocks [object ["type" .= ("file" :: Text), "url" .= ("u" :: Text)]]
        `shouldBe` Left (ContentFileUrlUnsupported "OpenAI Chat Completions does not support file URLs.")
