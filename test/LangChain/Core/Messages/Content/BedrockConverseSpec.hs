module LangChain.Core.Messages.Content.BedrockConverseSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , ReasoningContentBlock (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.BedrockConverse
  ( bedrockConverseTranslator
  , convertFromConverseInput
  )
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | Input document and image blocks of a Converse input.
txtDoc, pdfDoc, imageDoc, s3Doc :: Value
txtDoc =
  object ["document" .= document]
  where
    document =
      object
        [ "format" .= ("txt" :: Text)
        , "source" .= object ["text" .= ("doc_text_1" :: Text)]
        , "name" .= ("doc_name_1" :: Text)
        ]
pdfDoc =
  object ["document" .= document]
  where
    document =
      object
        [ "format" .= ("pdf" :: Text)
        , "source" .= object ["bytes" .= ("doc_text_2" :: Text)]
        ]
imageDoc =
  object ["image" .= image]
  where
    image =
      object
        [ "format" .= ("jpeg" :: Text)
        , "source" .= object ["bytes" .= ("image_bytes" :: Text)]
        ]
s3Doc =
  object ["document" .= document]
  where
    document =
      object
        [ "format" .= ("pdf" :: Text)
        , "source" .= object ["s3Location" .= ("bucket://key" :: Text)]
        ]

-- | The whole-message view of an array of blocks.
arrayView :: [Value] -> [Value] -> MessageView
arrayView blocks toolCalls =
  MessageView
    { viewContent = toJSON blocks
    , viewToolCalls = toolCalls
    , viewToolCallChunks = []
    , viewInvalidToolCalls = []
    , viewAdditionalKwargs = Map.empty
    , viewResponseMetadata = Map.empty
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

-- | The whole-message view of an empty text.
emptyView :: MessageView
emptyView =
  (arrayView [] [])
    { viewContent = String ""
    }

spec :: Spec
spec =
  describe "the Bedrock Converse translator" $ do
    describe "the reasoning conversions" $ do
      it "gives a reasoning_content item the reasoning and the signature extra" $ do
        let view =
              arrayView
                [ object
                    [ "type" .= ("reasoning_content" :: Text)
                    , "reasoning_content"
                        .= object
                          [ "text" .= ("foo" :: Text)
                          , "signature" .= ("foo_signature" :: Text)
                          ]
                    ]
                ]
                []
            result = translateMessage bedrockConverseTranslator view
        result
          `shouldBe` Just
            [ ReasoningBlock
                ReasoningContentBlock
                  { reasoningBlockReasoning = Just "foo"
                  , reasoningBlockId = Nothing
                  , reasoningBlockIndex = Nothing
                  , reasoningBlockExtras = Map.fromList [("signature", String "foo_signature")]
                  , reasoningBlockUnknownFields = Map.empty
                  }
            ]

      it "gives a reasoning_content item with redacted content only the redacted extra" $ do
        let view =
              arrayView
                [ object
                    [ "type" .= ("reasoning_content" :: Text)
                    , "reasoning_content"
                        .= object ["redacted_content" .= ("rsn_opaque" :: Text)]
                    ]
                ]
                []
            result = translateMessage bedrockConverseTranslator view
        result
          `shouldBe` Just
            [ ReasoningBlock
                ReasoningContentBlock
                  { reasoningBlockReasoning = Nothing
                  , reasoningBlockId = Nothing
                  , reasoningBlockIndex = Nothing
                  , reasoningBlockExtras = Map.fromList [("redacted_content", String "rsn_opaque")]
                  , reasoningBlockUnknownFields = Map.empty
                  }
            ]

    describe "the text conversions" $
      it "gives a text item with citations one annotation per citation" $ do
        let citation =
              object
                [ "title" .= ("Document Title" :: Text)
                , "source_content" .= toJSON [object ["text" .= ("The weather is sunny." :: Text)]]
                , "location" .= object ["page" .= (1 :: Int)]
                ]
            view =
              arrayView
                [ object
                    [ "type" .= ("text" :: Text)
                    , "text" .= ("Main header" :: Text)
                    , "citations" .= toJSON [citation]
                    ]
                ]
                []
            result = translateMessage bedrockConverseTranslator view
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
                            , citationStartIndex = Nothing
                            , citationEndIndex = Nothing
                            , citationCitedText = Just "The weather is sunny."
                            , citationExtras = Map.fromList [("location", object ["page" .= (1 :: Int)])]
                            }
                      ]
                  , textBlockId = Nothing
                  , textBlockIndex = Nothing
                  , textBlockExtras = Map.empty
                  }
            ]

    describe "the tool-use conversions" $
      it "prefers the message tool calls over the item fields" $ do
        let toolCall =
              object
                [ "name" .= ("get_weather" :: Text)
                , "id" .= ("call_123" :: Text)
                , "args" .= object ["city" .= ("Nassau" :: Text)]
                ]
            view =
              arrayView
                [ object
                    [ "type" .= ("tool_use" :: Text)
                    , "name" .= ("calc_temp" :: Text)
                    , "input" .= object ["city" .= ("Nassau" :: Text)]
                    ]
                ]
                [toolCall]
            result = translateMessage bedrockConverseTranslator view
        case result of
          Just [ToolCallBlock block] -> do
            toolCallBlockName block `shouldBe` "get_weather"
            toolCallBlockId block `shouldBe` Just "call_123"
            toolCallBlockArgs block `shouldBe` object ["city" .= ("Nassau" :: Text)]
          other -> expectationFailure ("expected one tool-call block, got " <> show other)

    describe "the Converse input conversion" $ do
      it "gives a txt document a plain-text block with its extra" $ do
        case convertFromConverseInput [txtDoc] of
          [TextPlainBlock block] -> do
            plainTextBlockText block `shouldBe` Just "doc_text_1"
            plainTextBlockExtras block `shouldBe` Map.fromList [("name", String "doc_name_1")]
          other -> expectationFailure ("expected one plain-text block, got " <> show other)

      it "gives a pdf document a file block of the base64 bytes" $ do
        case convertFromConverseInput [pdfDoc] of
          [FileBlock block] -> do
            fileBlockBase64 block `shouldBe` Just "ZG9jX3RleHRfMg=="
            fileBlockMimeType block `shouldBe` Just "application/pdf"
          other -> expectationFailure ("expected one file block, got " <> show other)

      it "gives an image an image block of the base64 bytes" $ do
        case convertFromConverseInput [imageDoc] of
          [ImageBlock block] -> do
            imageBlockBase64 block `shouldBe` Just "aW1hZ2VfYnl0ZXM="
            imageBlockMimeType block `shouldBe` Just "image/jpeg"
          other -> expectationFailure ("expected one image block, got " <> show other)

      it "keeps a document whose source is an S3 location non-standard" $ do
        case convertFromConverseInput [s3Doc] of
          [NonStandardBlock block] -> nonStandardBlockTyped block `shouldBe` True
          other -> expectationFailure ("expected one non-standard block, got " <> show other)

    describe "the empty-message rule" $
      it "gives an empty message with no additional data and no calls no blocks" $
        translateMessage bedrockConverseTranslator emptyView `shouldBe` Just []
