module LangChain.Core.Messages.ContentSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  , extractReasoningFromAdditionalKwargs
  , nonStandardBlock
  , populateExtras
  , toolCallId
  , viewContentBlocks
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | The JSON object of one block of each of the fifteen kinds.
blockObjects :: [(Text, Value)]
blockObjects =
  [ ( "text"
    , object
        [ "type" .= ("text" :: Text)
        , "text" .= ("Answer" :: Text)
        ]
    )
  , ( "reasoning"
    , object
        [ "type" .= ("reasoning" :: Text)
        , "reasoning" .= ("Think" :: Text)
        ]
    )
  , ( "refusal"
    , object
        [ "type" .= ("refusal" :: Text)
        , "refusal" .= ("blocked" :: Text)
        , "id" .= ("msg_1" :: Text)
        , "index" .= (2 :: Int)
        , "extras" .= object ["phase" .= ("final_answer" :: Text)]
        ]
    )
  , ( "tool_call"
    , object
        [ "type" .= ("tool_call" :: Text)
        , "id" .= ("call_1" :: Text)
        , "name" .= ("get_weather" :: Text)
        , "args" .= object ["location" .= ("San Francisco" :: Text)]
        ]
    )
  , ( "tool_call_chunk"
    , object
        [ "type" .= ("tool_call_chunk" :: Text)
        , "id" .= Null
        , "name" .= Null
        , "args" .= ("{\"loca" :: Text)
        , "index" .= (1 :: Int)
        ]
    )
  , ( "invalid_tool_call"
    , object
        [ "type" .= ("invalid_tool_call" :: Text)
        , "id" .= ("call_1" :: Text)
        , "name" .= ("f" :: Text)
        , "args" .= ("{" :: Text)
        , "error" .= ("bad json" :: Text)
        ]
    )
  , ( "server_tool_call"
    , object
        [ "type" .= ("server_tool_call" :: Text)
        , "id" .= ("srvtoolu_abc123" :: Text)
        , "name" .= ("web_search" :: Text)
        , "args" .= object ["query" .= ("weather" :: Text)]
        ]
    )
  , ( "server_tool_call_chunk"
    , object
        [ "type" .= ("server_tool_call_chunk" :: Text)
        , "name" .= ("web_search" :: Text)
        ]
    )
  , ( "server_tool_result"
    , object
        [ "type" .= ("server_tool_result" :: Text)
        , "tool_call_id" .= ("srvtoolu_abc123" :: Text)
        , "status" .= ("success" :: Text)
        , "output" .= object ["page" .= (1 :: Int)]
        ]
    )
  , ( "image"
    , object
        [ "type" .= ("image" :: Text)
        , "base64" .= ("<base64 image>" :: Text)
        , "mime_type" .= ("image/png" :: Text)
        ]
    )
  , ( "audio"
    , object
        [ "type" .= ("audio" :: Text)
        , "base64" .= ("<base64 audio>" :: Text)
        , "mime_type" .= ("audio/wav" :: Text)
        ]
    )
  , ( "video"
    , object
        [ "type" .= ("video" :: Text)
        , "file_id" .= ("vid_123" :: Text)
        ]
    )
  , ( "file"
    , object
        [ "type" .= ("file" :: Text)
        , "base64" .= ("<base64 pdf>" :: Text)
        , "mime_type" .= ("application/pdf" :: Text)
        ]
    )
  , ( "text-plain"
    , object
        [ "type" .= ("text-plain" :: Text)
        , "mime_type" .= ("text/plain" :: Text)
        , "text" .= ("doc_text_1" :: Text)
        , "title" .= ("doc_name_1" :: Text)
        , "url" .= ("file://doc_one.md" :: Text)
        ]
    )
  , ( "non_standard"
    , object
        [ "type" .= ("non_standard" :: Text)
        , "value" .= object ["cachePoint" .= object ["type" .= ("default" :: Text)]]
        ]
    )
  ]

-- | Round-trip a JSON block through the reader and the writer.
roundTrips :: Value -> Value
roundTrips = contentBlockToValue . contentBlockFromValue

-- | One arm built from each JSON kind of the known kinds.
blocks :: [ContentBlock]
blocks = map (contentBlockFromValue . snd) blockObjects

-- | The field a block writes, keyed by its name.
blockFields :: ContentBlock -> Map Text Value
blockFields block =
  case contentBlockToValue block of
    Object fields ->
      Map.fromList
        [ (Key.toText key, value)
        | (key, value) <- KeyMap.toList fields
        ]
    _ -> Map.empty

-- | The field a block writes for the given name.
blockField :: ContentBlock -> Text -> Maybe Value
blockField block key = Map.lookup key (blockFields block)

-- | Whether a text is @lc_@ followed by a version 4 UUID.
isAutoId :: Text -> Bool
isAutoId identifier =
  Text.isPrefixOf "lc_" identifier
    && Text.length identifier == 39
    && Text.all (`elem` ("0123456789abcdef-" :: String)) (Text.drop 4 identifier)
    && Text.index identifier 17 == '4'
    && Text.index identifier 22 `elem` ("89ab" :: String)

-- | Read the text of a JSON string value.
stringOf :: Value -> Text
stringOf (String text) = text
stringOf _ = ""

-- | The citation the factory tests build.
citation :: Annotation
citation =
  CitationAnnotation
    Citation
      { citationId = Nothing
      , citationUrl = Nothing
      , citationTitle = Nothing
      , citationStartIndex = Nothing
      , citationEndIndex = Nothing
      , citationCitedText = Just "The weather is sunny."
      , citationExtras = Map.empty
      }

-- | Assert that the result carries the expected error.
assertError :: ContentError -> Either ContentError a -> IO ()
assertError expected result = case result of
  Left err -> err `shouldBe` expected
  Right _ -> expectationFailure "expected an error"

-- | The generated identifier the block writes, failing the example otherwise.
--
-- A failed example is an error, because the caller wants the identifier value.
generatedId :: ContentBlock -> IO Text
generatedId block =
  case blockField block "id" of
    Just value
      | isAutoId (stringOf value) -> pure (stringOf value)
      | otherwise -> error ("expected an lc_ UUID4 identifier: " <> show value)
    _ -> error "expected an lc_ UUID4 identifier"

-- | The whole-message view of a content value, with no tool calls.
toWholeView :: Value -> MessageView
toWholeView content =
  MessageView
    { viewContent = content
    , viewToolCalls = []
    , viewToolCallChunks = []
    , viewInvalidToolCalls = []
    , viewAdditionalKwargs = Map.empty
    , viewResponseMetadata = Map.empty
    , viewChunkPosition = Nothing
    , viewIsChunk = False
    }

-- | The chunk view that closes a stream.
toChunkView :: MessageView
toChunkView =
  (toWholeView (String "hi"))
    { viewChunkPosition = Just ChunkPositionLast
    , viewIsChunk = True
    }

spec :: Spec
spec = describe "LangChain.Core.Messages.Content" $ do
  describe "the translator foundation" $ do
    it "distinguishes Just [] from Nothing for a whole message" $ do
      let view =
            MessageView
              { viewContent = String "hi"
              , viewToolCalls = []
              , viewToolCallChunks = []
              , viewInvalidToolCalls = []
              , viewAdditionalKwargs = Map.empty
              , viewResponseMetadata = Map.empty
              , viewChunkPosition = Nothing
              , viewIsChunk = False
              }
          emptyAnswer = Translator (\_ -> Just []) (\_ -> Just [])
          declined = Translator (\_ -> Nothing) (\_ -> Nothing)
      translateMessage emptyAnswer view `shouldBe` Just []
      translateMessage declined view `shouldBe` Nothing

    it "gives a whole-message view no chunk position" $ do
      let view = toWholeView (String "hi")
      viewChunkPosition view `shouldBe` Nothing
      viewIsChunk view `shouldBe` False
      viewChunkPosition toChunkView `shouldBe` Just ChunkPositionLast

    it "reads a tool call without an identifier as None" $
      toolCallId (object ["name" .= ("foo" :: Text), "args" .= object []])
        `shouldBe` Nothing

    it "keeps a null entry in the populated extras" $
      populateExtras ["type", "known"]
        ( object
            [ "type" .= ("text" :: Text)
            , "known" .= ("kept-known" :: Text)
            , "signature" .= ("abc" :: Text)
            , "cache" .= Null
            ]
        )
        `shouldBe` Map.fromList [("signature", String "abc"), ("cache", Null)]

    it "extracts the reasoning string from the additional data" $ do
      extractReasoningFromAdditionalKwargs
        (Map.fromList [("reasoning_content", String "thinking")])
        `shouldBe` Just "thinking"
      extractReasoningFromAdditionalKwargs Map.empty `shouldBe` Nothing

    it "keeps translating the same view twice to the same blocks" $ do
      let original =
            object
              [ "type" .= ("something_else" :: Text)
              , "foo" .= ("bar" :: Text)
              , "index" .= (3 :: Int)
              ]
          view = toWholeView (toJSON [original])
          wrapper =
            Translator
              (\v -> Just (map nonStandardBlock (viewContentBlocks v)))
              (\v -> Just (map nonStandardBlock (viewContentBlocks v)))
          firstRun = translateMessage wrapper view
      translateMessage wrapper view `shouldBe` firstRun
      viewContent view `shouldBe` toJSON [original]
      case firstRun of
        Just [NonStandardBlock wrapped] -> do
          nonStandardBlockTyped wrapped `shouldBe` True
          nonStandardBlockIndex wrapped `shouldBe` Just (BlockIndexInt 3)
          nonStandardBlockValue wrapped `shouldBe` original
        other -> expectationFailure ("expected one wrapped block, got " <> show other)

    it "lifts an index onto the wrapper without mutating the source" $ do
      let original =
            object
              [ "type" .= ("unknown_kind" :: Text)
              , "id" .= ("blk_7" :: Text)
              , "index" .= ("pos_2" :: Text)
              ]
          wrapped = nonStandardBlock original
      case wrapped of
        NonStandardBlock record -> do
          nonStandardBlockValue record `shouldBe` original
          nonStandardBlockId record `shouldBe` Just "blk_7"
          nonStandardBlockIndex record `shouldBe` Just (BlockIndexText "pos_2")
        other -> expectationFailure ("expected a wrapper, got " <> show other)

  describe "the block sum" $ do
    it "holds one arm per kind of the fifteen known kinds" $
      length blocks `shouldBe` 15

    it "derives Eq and Show on every arm" $ do
      blocks `shouldBe` blocks
      map (null . show) blocks `shouldBe` replicate 15 False

    it "reads and writes an object of every kind back unchanged" $
      map (roundTrips . snd) blockObjects `shouldBe` map snd blockObjects

  describe "an unknown provider block" $
    it "is kept as a non-standard block whose value is the same object" $ do
      let value = object ["type" .= ("thinking" :: Text), "thinking" .= ("hm" :: Text)]
      contentBlockFromValue value
        `shouldBe` NonStandardBlock
          (NonStandardContentBlock False value Nothing Nothing)

  describe "reasoning" $
    it "keeps a redacted reasoning block with its one extra and no reasoning field" $ do
      let value =
            object
              [ "type" .= ("reasoning" :: Text)
              , "extras" .= object ["redacted_content" .= ("rsn_opaque" :: Text)]
              ]
      roundTrips value `shouldBe` value

  describe "a bare text" $
    it "becomes a text block" $
      contentBlockFromValue (String "Solo")
        `shouldBe` TextBlock (TextContentBlock "Solo" [] Nothing Nothing Map.empty)

  describe "a text block" $ do
    it "keeps one citation annotation" $
      contentBlockFromValue
        (object
           [ "type" .= ("text" :: Text)
           , "text" .= ("It's sunny." :: Text)
           , "annotations"
               .= [ object
                      [ "type" .= ("citation" :: Text)
                      , "cited_text" .= ("The weather is sunny." :: Text)
                      , "start_index" .= (0 :: Int)
                      , "end_index" .= (13 :: Int)
                      ]
                  ]
           ])
        `shouldBe` TextBlock
          ( TextContentBlock
              "It's sunny."
              [ CitationAnnotation
                  Citation
                    { citationId = Nothing
                    , citationUrl = Nothing
                    , citationTitle = Nothing
                    , citationStartIndex = Just 0
                    , citationEndIndex = Just 13
                    , citationCitedText = Just "The weather is sunny."
                    , citationExtras = Map.empty
                    }
              ]
              Nothing
              Nothing
              Map.empty
          )

    it "writes an unknown annotation as a non-standard annotation" $ do
      let value =
            object
              [ "type" .= ("text" :: Text)
              , "text" .= ("Hi" :: Text)
              , "annotations" .= [object ["bar" .= ("baz" :: Text)]]
              ]
      roundTrips value
        `shouldBe` object
          [ "type" .= ("text" :: Text)
          , "text" .= ("Hi" :: Text)
          , "annotations"
              .= [ object
                     [ "type" .= ("non_standard_annotation" :: Text)
                     , "value" .= object ["bar" .= ("baz" :: Text)]
                     ]
                 ]
          ]

  describe "an image by URL" $
    it "round-trips without a base64 or a mime type" $
      roundTrips (object ["type" .= ("image" :: Text), "url" .= ("https://example.com/image.png" :: Text)])
        `shouldBe` object ["type" .= ("image" :: Text), "url" .= ("https://example.com/image.png" :: Text)]

  describe "a failed server tool result" $
    it "round-trips its error status and its output" $ do
      let value =
            object
              [ "type" .= ("server_tool_result" :: Text)
              , "tool_call_id" .= ("srvtoolu_abc123" :: Text)
              , "status" .= ("error" :: Text)
              , "output" .= object ["reason" .= ("rate limited" :: Text)]
              ]
      roundTrips value `shouldBe` value

  describe "a non-standard block" $
    it "round-trips its payload and carries no extras" $
      roundTrips (snd (last blockObjects)) `shouldBe` snd (last blockObjects)

  describe "the factories" $ do
    it "generates an lc_ UUID4 identifier for a text block built without one" $ do
      result <- createTextBlock "Hello" defaultCreateOptions Nothing
      case result of
        Right (TextBlock block) ->
          case textBlockId block of
            Just identifier -> identifier `shouldSatisfy` isAutoId
            _ -> expectationFailure "expected a generated identifier"
        _ -> expectationFailure "expected a text block"

    it "keeps the identifier a caller supplies" $ do
      result <-
        createTextBlock "Hello" defaultCreateOptions {createOptionId = Just "call_1"} Nothing
      result
        `shouldBe` Right (TextBlock (TextContentBlock "Hello" [] (Just "call_1") Nothing Map.empty))

    it "keeps the extras that are not null and drops the null ones" $ do
      result <-
        createTextBlock
          "Hello"
          defaultCreateOptions
            { createOptionExtras = Map.fromList [("signature", String "abc"), ("cache", Null)] }
          Nothing
      case result of
        Right (TextBlock block) ->
          textBlockExtras block `shouldBe` Map.fromList [("signature", String "abc")]
        _ -> expectationFailure "expected a text block"

    it "writes a reasoning block without text as an empty reasoning and a generated identifier" $ do
      result <- createReasoningBlock Nothing defaultCreateOptions
      case result of
        Right block@(ReasoningBlock _) -> do
          identifier <- generatedId block
          blockFields block
            `shouldBe` Map.fromList
              [ ("type", String "reasoning")
              , ("reasoning", String "")
              , ("id", String identifier)
              ]
        _ -> error "expected a reasoning block"

    it "generates an identifier for a tool call without one" $ do
      result <-
        createToolCallBlock
          "get_weather"
          (object ["location" .= ("San Francisco" :: Text)])
          defaultCreateOptions
      case result of
        Right block@(ToolCallBlock _) -> void (generatedId block)
        _ -> error "expected a tool call block"

    it "builds a non-standard block with a generated identifier and no extras" $ do
      result <- createNonStandardBlock (object []) defaultCreateOptions
      case result of
        Right block@(NonStandardBlock _) -> do
          blockField block "extras" `shouldBe` Nothing
          void (generatedId block)
        _ -> error "expected a non-standard block"

    it "builds an image by URL without a base64 or a mime type" $ do
      result <-
        createImageBlock (Just "https://example.com/image.png") Nothing Nothing Nothing defaultCreateOptions
      case result of
        Right (ImageBlock block) -> do
          imageBlockUrl block `shouldBe` Just "https://example.com/image.png"
          imageBlockBase64 block `shouldBe` Nothing
          imageBlockMimeType block `shouldBe` Nothing
        _ -> expectationFailure "expected an image block"

    it "builds an image by file identifier" $ do
      result <- createImageBlock Nothing Nothing (Just "file-abc123") Nothing defaultCreateOptions
      case result of
        Right (ImageBlock block) ->
          imageBlockFileId block `shouldBe` Just "file-abc123"
        _ -> expectationFailure "expected an image block"

    it "accepts an image of base64 without a mime type" $ do
      result <- createImageBlock Nothing (Just "aGk=") Nothing Nothing defaultCreateOptions
      case result of
        Right (ImageBlock block) -> imageBlockBase64 block `shouldBe` Just "aGk="
        _ -> expectationFailure "expected an image block"

    it "refuses an image with no url, base64 or file_id" $
      createImageBlock Nothing Nothing Nothing Nothing defaultCreateOptions
        >>= assertError (ContentMissingSource "Must provide one of: url, base64, or file_id")

    it "accepts an audio of base64 with its mime type" $ do
      result <-
        createAudioBlock Nothing (Just "<base64 string>") Nothing (Just "audio/wav") defaultCreateOptions
      case result of
        Right (AudioBlock block) -> do
          audioBlockBase64 block `shouldBe` Just "<base64 string>"
          audioBlockMimeType block `shouldBe` Just "audio/wav"
          audioBlockUrl block `shouldBe` Nothing
        _ -> expectationFailure "expected an audio block"

    it "refuses an audio of base64 without a mime type" $
      createAudioBlock Nothing (Just "<base64 string>") Nothing Nothing defaultCreateOptions
        >>= assertError (ContentMissingMimeType "mime_type is required when using base64 data")

    it "refuses a video of base64 without a mime type" $
      createVideoBlock Nothing (Just "<base64 video>") Nothing Nothing defaultCreateOptions
        >>= assertError (ContentMissingMimeType "mime_type is required when using base64 data")

    it "builds a video by file identifier" $ do
      result <- createVideoBlock Nothing Nothing (Just "vid_123") Nothing defaultCreateOptions
      case result of
        Right (VideoBlock block) -> videoBlockFileId block `shouldBe` Just "vid_123"
        _ -> expectationFailure "expected a video block"

    it "refuses a file with no source" $
      createFileBlock Nothing Nothing Nothing Nothing defaultCreateOptions
        >>= assertError (ContentMissingSource "Must provide one of: url, base64, or file_id")

    it "refuses a file of base64 without a mime type" $
      createFileBlock Nothing (Just "<base64 pdf>") Nothing Nothing defaultCreateOptions
        >>= assertError (ContentMissingMimeType "mime_type is required when using base64 data")

    it "writes a plain-text document with its title and a generated identifier" $ do
      result <- createPlainTextBlock (Just "doc_text_1") (Just "doc_name_1") Nothing defaultCreateOptions
      case result of
        Right block@(TextPlainBlock _) -> do
          blockField block "mime_type" `shouldBe` Just (String "text/plain")
          blockField block "title" `shouldBe` Just (String "doc_name_1")
          void (generatedId block)
        _ -> error "expected a plain-text block"

    it "builds a citation with a generated identifier" $ do
      result <-
        createCitation
          defaultCreateOptions
          (Just "https://example.com")
          (Just "Example Site")
          (Just 0)
          (Just 13)
          (Just "Test response")
      case result of
        Right (CitationAnnotation record) -> do
          citationUrl record `shouldBe` Just "https://example.com"
          citationStartIndex record `shouldBe` Just 0
          case citationId record of
            Just identifier -> identifier `shouldSatisfy` isAutoId
            _ -> expectationFailure "expected a generated identifier"
        _ -> expectationFailure "expected a citation annotation"

  describe "the data-block predicates" $ do
    it "answers yes for the five data kinds with a source field" $ do
      isDataContentBlock (object ["type" .= ("video" :: Text), "file_id" .= ("vid_123" :: Text)])
        `shouldBe` True
      isDataContentBlock
        (object ["type" .= ("text-plain" :: Text), "text" .= ("document content" :: Text)])
        `shouldBe` True

    it "answers no for a text block and for an image with no source" $ do
      isDataContentBlock (object ["type" .= ("text" :: Text), "text" .= ("foo" :: Text)]) `shouldBe` False
      isDataContentBlock (object ["type" .= ("image" :: Text)]) `shouldBe` False

  describe "the typed data arm" $
    it "is a data block where a text arm is not" $ do
      isDataBlock
        ( ImageBlock
            ImageContentBlock
              { imageBlockFileId = Nothing
              , imageBlockMimeType = Nothing
              , imageBlockUrl = Just "https://x"
              , imageBlockBase64 = Nothing
              , imageBlockId = Nothing
              , imageBlockIndex = Nothing
              , imageBlockExtras = Map.empty
              , imageBlockUnknownFields = Map.empty
              }
        )
        `shouldBe` True
      isDataBlock (TextBlock (TextContentBlock "foo" [] Nothing Nothing Map.empty)) `shouldBe` False
