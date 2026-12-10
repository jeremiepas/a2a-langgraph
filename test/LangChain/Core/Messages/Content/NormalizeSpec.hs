module LangChain.Core.Messages.Content.NormalizeSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content
    ( AudioContentBlock (..)
    , ContentBlock (..)
    , FileContentBlock (..)
    , ImageContentBlock (..)
    , PlainTextContentBlock (..)
    , TextContentBlock (..)
    , blocksFromValue
    , blocksToValue
    )
import LangChain.Core.Messages.Content.Normalize
    ( ContentNormalizable (..)
    , NormalizeTestMessage (..)
    , messageWithContentBlocks
    , isOpenAIDataBlock
    , parseDataUri
    , filterInvocationParamsForTracing
    , normalizeMessage
    )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.Normalize" $ do
    it "reads the content and metadata of a test message" $ do
      let content = String "Hello"
          metadata = Map.fromList [("key", String "value")]
          message = NormalizeTestMessage content metadata
      normalizableContent message `shouldBe` content
      normalizableResponseMetadata message `shouldBe` metadata

    it "replaces the content and keeps the metadata" $ do
      let content = String "before"
          metadata = Map.fromList [("key", String "value")]
          message = NormalizeTestMessage content metadata
          replacement =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("after" :: Text)
              ]
          updated = withNormalizableContent replacement message
      normalizableContent updated `shouldBe` replacement
      normalizableResponseMetadata updated `shouldBe` metadata

    it "replaces the metadata and keeps the content" $ do
      let content = object ["type" .= ("text" :: Text), "text" .= ("Hello" :: Text)]
          metadata = Map.fromList [("key", String "value")]
          replacement = Map.fromList [("source", String "norm")]
          message = NormalizeTestMessage content metadata
          updated = withNormalizableResponseMetadata replacement message
      normalizableContent updated `shouldBe` content
      normalizableResponseMetadata updated `shouldBe` replacement

    it "round trips the content and metadata through the four accessors" $ do
      let content =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("Hello" :: Text)
              ]
          metadata = Map.fromList [("source", String "norm")]
          message = NormalizeTestMessage content metadata
          roundTripped =
            withNormalizableContent (normalizableContent message)
              ( withNormalizableResponseMetadata
                  (normalizableResponseMetadata message)
                  message
              )
      roundTripped `shouldBe` message

    it "replaces the content with blocks, records the output version and keeps the metadata" $ do
      let blocks = [TextBlock (TextContentBlock
            { textBlockText = "block"
            , textBlockAnnotations = []
            , textBlockId = Nothing
            , textBlockIndex = Nothing
            , textBlockExtras = Map.empty
            })]
          version = "v1"
          message =
            NormalizeTestMessage
              (String "before")
              (Map.fromList [("keep", String "y")])
          expected =
            NormalizeTestMessage
              (blocksToValue blocks)
              (Map.fromList
                 [ ("output_version", String version)
                 , ("keep", String "y")
                 ])
      messageWithContentBlocks version blocks message `shouldBe` expected

    it "accepts an image_url block only when the filter names image_url" $ do
      let block = object
            [ "type" .= ("image_url" :: Text)
            , "image_url" .= object
                  [ "url" .= ("http://example.com/a.png" :: Text)
                  ]
            ]
      isOpenAIDataBlock (Just "image_url") block `shouldBe` True
      isOpenAIDataBlock (Just "input_audio") block `shouldBe` False

    it "accepts an input_audio block only when the filter names input_audio" $ do
      let block = object
            [ "type" .= ("input_audio" :: Text)
            , "input_audio" .= object
                  [ "data" .= ("abc123" :: Text)
                  , "format" .= ("wav" :: Text)
                  ]
            ]
      isOpenAIDataBlock (Just "input_audio") block `shouldBe` True
      isOpenAIDataBlock (Just "file") block `shouldBe` False

    it "accepts a file block only when the filter names file" $ do
      let block = object
            [ "type" .= ("file" :: Text)
            , "file" .= object ["file_id" .= ("file_123" :: Text)]
            ]
      isOpenAIDataBlock (Just "file") block `shouldBe` True
      isOpenAIDataBlock (Just "image_url") block `shouldBe` False

    it "accepts any of the three block shapes when the filter is Nothing" $ do
      let imageBlock = object
            [ "type" .= ("image_url" :: Text)
            , "image_url" .= object ["url" .= ("http://example.com/a.png" :: Text)]
            ]
          audioBlock = object
            [ "type" .= ("input_audio" :: Text)
            , "input_audio" .= object
                  [ "data" .= ("abc123" :: Text)
                  , "format" .= ("wav" :: Text)
                  ]
            ]
          fileBlock = object
            [ "type" .= ("file" :: Text)
            , "file" .= object ["file_data" .= ("base64data" :: Text)]
            ]
      isOpenAIDataBlock Nothing imageBlock `shouldBe` True
      isOpenAIDataBlock Nothing audioBlock `shouldBe` True
      isOpenAIDataBlock Nothing fileBlock `shouldBe` True

    it "rejects blocks whose nested value is missing or malformed" $ do
      let malformed = object
            [ "type" .= ("image_url" :: Text)
            , "image_url" .= object ["foo" .= ("bar" :: Text)]
            ]
          incompleteAudio = object
            [ "type" .= ("input_audio" :: Text)
            , "input_audio" .= object ["data" .= ("abc123" :: Text)]
            ]
      isOpenAIDataBlock (Just "image_url") malformed `shouldBe` False
      isOpenAIDataBlock (Just "input_audio") incompleteAudio `shouldBe` False
      isOpenAIDataBlock (Just "unknown_kind") incompleteAudio `shouldBe` False

    it "parses a data URI into its MIME type and data" $ do
      let uri = "data:image/jpeg;base64,/9j/4AAQSkZJRg"
      parseDataUri uri `shouldBe` Just ("image/jpeg", "/9j/4AAQSkZJRg")

    it "returns Nothing for text that is not a data URI" $ do
      parseDataUri "not a data uri" `shouldBe` Nothing

    it "returns Nothing for a data URI with no MIME type" $ do
      parseDataUri "data:;base64,/9j/4AAQSkZJRg" `shouldBe` Nothing

    it "drops tools, functions, messages and response_format but keeps temperature" $ do
      let params =
            object
              [ "tools" .= object ["foo" .= ("bar" :: Text)]
              , "functions" .= object ["foo" .= ("bar" :: Text)]
              , "messages" .= object ["foo" .= ("bar" :: Text)]
              , "response_format" .= object ["type" .= ("text" :: Text)]
              , "temperature" .= (0.5 :: Double)
              ]
          filtered = filterInvocationParamsForTracing params
      filtered `shouldBe` object ["temperature" .= (0.5 :: Double)]

    it "normalises an input_audio and a file block into standard blocks" $ do
      let audioBlock =
            object
              [ "type" .= ("input_audio" :: Text)
              , "input_audio" .= object
                    [ "data" .= ("base64audio" :: Text)
                    , "format" .= ("wav" :: Text)
                    ]
              ]
          fileBlock =
            object
              [ "type" .= ("file" :: Text)
              , "file" .= object
                    [ "file_data" .= ("base64file" :: Text)
                    , "filename" .= ("dragonomicon.pdf" :: Text)
                    ]
              ]
          content = toJSON [audioBlock, fileBlock]
          message = NormalizeTestMessage content Map.empty
          blocks = blocksFromValue (normalizableContent (normalizeMessage message))
      length blocks `shouldBe` 2
      case blocks of
        AudioBlock audio : _ -> do
          audioBlockMimeType audio `shouldBe` Just ("audio/wav" :: Text)
          audioBlockBase64 audio `shouldBe` Just "base64audio"
        FileBlock file : _ -> do
          fileBlockMimeType file `shouldBe` Just ("application/pdf" :: Text)
          fileBlockExtras file `shouldBe` Map.fromList [("filename", String "dragonomicon.pdf")]
        _ ->
          expectationFailure "expected an audio and a file block"

    it "leaves a standard message unchanged" $ do
      let content = toJSON [String "plain text"]
          message = NormalizeTestMessage content Map.empty
      normalizableContent (normalizeMessage message) `shouldBe` content

    it "returns the same image_url message, unchanged" $ do
      let block = object
            [ "type" .= ("image_url" :: Text)
            , "image_url" .= object ["url" .= ("http://example.com/a.png" :: Text)]
            ]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
      normalizeMessage message == message

    it "returns the same standard block message, unchanged" $ do
      let block = object ["type" .= ("text" :: Text), "text" .= ("hello" :: Text)]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
      normalizeMessage message == message

    it "returns the same block array message, unchanged and not a copy" $ do
      let content = toJSON [String "one", String "two"]
          message = NormalizeTestMessage content Map.empty
      normalizeMessage message == message

    it "leaves a malformed input_image and file block message unchanged" $ do
      let inputImage = object ["type" .= ("input_image" :: Text)]
          file = object ["type" .= ("file" :: Text)]
          content = toJSON [inputImage, file]
          message = NormalizeTestMessage content Map.empty
      normalizeMessage message == message

    it "converts a v0 image block by URL into an image block" $ do
      let block = object
            [ "type" .= ("image" :: Text)
            , "source_type" .= ("url" :: Text)
            , "url" .= ("http://example.com/cat.jpg" :: Text)
            ]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
          blocks = blocksFromValue (normalizableContent (normalizeMessage message))
      length blocks `shouldBe` 1
      case blocks of
        ImageBlock image : _ -> do
          imageBlockUrl image `shouldBe` Just ("http://example.com/cat.jpg" :: Text)
          imageBlockMimeType image `shouldBe` Nothing
          imageBlockBase64 image `shouldBe` Nothing
          imageBlockFileId image `shouldBe` Nothing
        _ ->
          expectationFailure "expected an image block"

    it "converts a v0 image block by base64 into an image block with its MIME type" $ do
      let block = object
            [ "type" .= ("image" :: Text)
            , "source_type" .= ("base64" :: Text)
            , "data" .= ("iVBORw0KGgo=" :: Text)
            , "mime_type" .= ("image/png" :: Text)
            ]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
          blocks = blocksFromValue (normalizableContent (normalizeMessage message))
      length blocks `shouldBe` 1
      case blocks of
        ImageBlock image : _ -> do
          imageBlockBase64 image `shouldBe` Just ("iVBORw0KGgo=" :: Text)
          imageBlockMimeType image `shouldBe` Just ("image/png" :: Text)
          imageBlockUrl image `shouldBe` Nothing
        _ ->
          expectationFailure "expected an image block"

    it "converts a v0 image block by identifier into an image block with a file_id" $ do
      let block = object
            [ "type" .= ("image" :: Text)
            , "source_type" .= ("id" :: Text)
            , "id" .= ("file_123" :: Text)
            ]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
          blocks = blocksFromValue (normalizableContent (normalizeMessage message))
      length blocks `shouldBe` 1
      case blocks of
        ImageBlock image : _ -> do
          imageBlockFileId image `shouldBe` Just ("file_123" :: Text)
          imageBlockUrl image `shouldBe` Nothing
          imageBlockBase64 image `shouldBe` Nothing
        _ ->
          expectationFailure "expected an image block"

    it "converts a v0 file block with a text source into a plain-text block" $ do
      let block = object
            [ "type" .= ("file" :: Text)
            , "source_type" .= ("text" :: Text)
            , "url" .= ("https://docs.example.com/guide" :: Text)
            ]
          content = toJSON [block]
          message = NormalizeTestMessage content Map.empty
          blocks = blocksFromValue (normalizableContent (normalizeMessage message))
      length blocks `shouldBe` 1
      case blocks of
        TextPlainBlock text : _ -> do
          plainTextBlockText text `shouldBe` Just ("https://docs.example.com/guide" :: Text)
          plainTextBlockTitle text `shouldBe` Nothing
          plainTextBlockContext text `shouldBe` Nothing
        _ ->
          expectationFailure "expected a plain-text block"
