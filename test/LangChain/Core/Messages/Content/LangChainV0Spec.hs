module LangChain.Core.Messages.Content.LangChainV0Spec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , PlainTextContentBlock (..)
  , TextContentBlock (..)
  , contentBlockToValue
  )
import LangChain.Core.Messages.Content.LangChainV0
  ( convertLegacyV0ContentBlockToV1
  , convertV0MultimodalInputToV1
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.LangChainV0" $ do
    it "converts URL, base64 and id image sources" $ do
      let urlBlock =
            object
              [ "type" .= ("image" :: String)
              , "source_type" .= ("url" :: String)
              , "url" .= ("https://example.com/image.png" :: String)
              ]
          base64Block =
            object
              [ "type" .= ("image" :: String)
              , "source_type" .= ("base64" :: String)
              , "data" .= ("<base64 data>" :: String)
              , "mime_type" .= ("image/png" :: String)
              ]
          idBlock =
            object
              [ "type" .= ("image" :: String)
              , "source_type" .= ("id" :: String)
              , "id" .= ("<file id>" :: String)
              ]
      map convertLegacyV0ContentBlockToV1 [urlBlock, base64Block, idBlock]
        `shouldBe` [ ImageBlock (emptyImage {imageBlockUrl = Just "https://example.com/image.png"})
                   , ImageBlock
                       ( emptyImage
                           { imageBlockBase64 = Just "<base64 data>"
                           , imageBlockMimeType = Just "image/png"
                           }
                       )
                   , ImageBlock (emptyImage {imageBlockFileId = Just "<file id>"})
                   ]

    it "keeps non-null unknown fields as extras" $ do
      let block =
            object
              [ "type" .= ("image" :: String)
              , "source_type" .= ("url" :: String)
              , "url" .= ("https://example.com/image.png" :: String)
              , "alt_text" .= ("An example image" :: String)
              , "caption" .= ("Example caption" :: String)
              , "name" .= ("example_image" :: String)
              , "description" .= Null
              , "attribution" .= Null
              ]
          extras =
            Map.fromList
              [ ("alt_text", String "An example image")
              , ("caption", String "Example caption")
              , ("name", String "example_image")
              ]
      convertLegacyV0ContentBlockToV1 block
        `shouldBe` ImageBlock
          ( emptyImage
              { imageBlockUrl = Just "https://example.com/image.png"
              , imageBlockExtras = extras
              }
          )

    it "converts a text source to a text-plain block" $ do
      let block =
            object
              [ "type" .= ("file" :: String)
              , "source_type" .= ("text" :: String)
              , "url" .= ("<document text>" :: String)
              ]
          expected =
            TextPlainBlock
              PlainTextContentBlock
                { plainTextBlockText = Just "<document text>"
                , plainTextBlockTitle = Nothing
                , plainTextBlockContext = Nothing
                , plainTextBlockFileId = Nothing
                , plainTextBlockUrl = Nothing
                , plainTextBlockBase64 = Nothing
                , plainTextBlockId = Nothing
                , plainTextBlockIndex = Nothing
                , plainTextBlockExtras = Map.empty
                , plainTextBlockUnknownFields = Map.empty
                }
      convertLegacyV0ContentBlockToV1 block `shouldBe` expected
      contentBlockToValue (convertLegacyV0ContentBlockToV1 block)
        `shouldBe` object
          [ "type" .= ("text-plain" :: String)
          , "mime_type" .= ("text/plain" :: String)
          , "text" .= ("<document text>" :: String)
          ]

    it "unwraps a non-standard block before converting it" $ do
      let rawImage =
            object
              [ "type" .= ("image" :: String)
              , "source_type" .= ("url" :: String)
              , "url" .= ("https://example.com/image.png" :: String)
              ]
          wrapped =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = True
                , nonStandardBlockValue = rawImage
                , nonStandardBlockId = Nothing
                , nonStandardBlockIndex = Nothing
                }
      convertV0MultimodalInputToV1 [wrapped]
        `shouldBe` [ImageBlock (emptyImage {imageBlockUrl = Just "https://example.com/image.png"})]

    it "passes an already standard block through unchanged" $ do
      let text =
            TextBlock
              TextContentBlock
                { textBlockText = "Hello"
                , textBlockAnnotations = []
                , textBlockId = Nothing
                , textBlockIndex = Nothing
                , textBlockExtras = Map.empty
                }
      convertV0MultimodalInputToV1 [text] `shouldBe` [text]

    it "wraps a block of unknown type as non-standard" $ do
      let unknown = object ["type" .= ("thinking" :: String), "thinking" .= ("hm" :: String)]
          wrapped =
            NonStandardBlock
              NonStandardContentBlock
                { nonStandardBlockTyped = True
                , nonStandardBlockValue = unknown
                , nonStandardBlockId = Nothing
                , nonStandardBlockIndex = Nothing
                }
      convertV0MultimodalInputToV1 [wrapped]
        `shouldBe` [wrapped]

-- | An image block with no field set.
emptyImage :: ImageContentBlock
emptyImage =
  ImageContentBlock
    { imageBlockFileId = Nothing
    , imageBlockMimeType = Nothing
    , imageBlockUrl = Nothing
    , imageBlockBase64 = Nothing
    , imageBlockId = Nothing
    , imageBlockIndex = Nothing
    , imageBlockExtras = Map.empty
    , imageBlockUnknownFields = Map.empty
    }
