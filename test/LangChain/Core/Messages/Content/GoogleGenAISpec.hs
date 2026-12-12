module LangChain.Core.Messages.Content.GoogleGenAISpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , AudioContentBlock (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , NonStandardContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.GoogleGenAI
  ( genAITranslator
  , translateGenAIListContent
  , translateGenAIStringContent
  , translateGroundingMetadataToCitations
  )
import LangChain.Core.Messages.Content.GoogleVertexAI (googleVertexAITranslator)
import LangChain.Core.Messages.Content.Translate (MessageView (..), Translator (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The grounding metadata of a single support over one chunk.
metadataOf :: Value -> [Value] -> Value -> Value
metadataOf chunk scores queries =
  object
    [ "grounding_chunks" .= [chunk]
    , "grounding_supports"
        .= [ object
               [ "segment"
                   .= object
                     [ "start_index" .= (0 :: Int)
                     , "end_index" .= (13 :: Int)
                     , "text" .= ("Test response" :: String)
                     ]
               , "grounding_chunk_indices" .= [0 :: Int]
               , "confidence_scores" .= scores
               ]
           ]
    , "web_search_queries" .= queries
    ]

-- | A message view whose content is a list of items.
listView :: [Value] -> MessageView
listView items = MessageView (toJSON items) [] [] [] Map.empty Map.empty Nothing False

imagesOf :: [ContentBlock] -> [ImageContentBlock]
imagesOf blocks = [b | ImageBlock b <- blocks]

refusalsOf :: [ContentBlock] -> [RefusalContentBlock]
refusalsOf blocks = [b | RefusalBlock b <- blocks]

callsOf ::[ContentBlock] -> [ToolCallContentBlock]
callsOf blocks = [b | ToolCallBlock b <- blocks]

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.GoogleGenAI" $ do
    it "re-exports the GenAI translator from the Vertex AI module" $ do
      let textItem = listView [object ["type" .= ("text" :: String), "text" .= ("hi" :: String)]]
          views =
            [ textItem
            , (listView []) {viewContent = String "hello"}
            , (listView []) {viewContent = String ""}
            ]
      map (translateMessage googleVertexAITranslator) views
        `shouldBe` map (translateMessage genAITranslator) views
      map (translateChunk googleVertexAITranslator) views
        `shouldBe` map (translateChunk genAITranslator) views
      translateMessage googleVertexAITranslator textItem `shouldBe` Just [TextBlock (TextContentBlock "hi" [] Nothing Nothing Map.empty)]
    it "turns a web grounding support into one citation with metadata" $ do
      let chunk =
            object
              [ "web"
                  .= object
                    [ "uri" .= ("https://example.com" :: String)
                    , "title" .= ("Example Site" :: String)
                    ]
              , "maps" .= (Nothing :: Maybe Int)
              ]
          metadata = metadataOf chunk [] (toJSON ["test query" :: String])
      translateGroundingMetadataToCitations metadata
        `shouldBe` [ Citation
                       { citationId = Nothing
                       , citationUrl = Just "https://example.com"
                       , citationTitle = Just "Example Site"
                       , citationStartIndex = Just 0
                       , citationEndIndex = Just 13
                       , citationCitedText = Just "Test response"
                       , citationExtras =
                           Map.singleton
                             "google_ai_metadata"
                             ( object
                                 [ "web_search_queries" .= ["test query" :: String]
                                 , "grounding_chunk_index" .= (0 :: Int)
                                 , "confidence_scores" .= ([] :: [Double])
                                 ]
                             )
                       }
                   ]

    it "keeps place_id and confidence scores in maps metadata" $ do
      let chunk =
            object
              [ "maps"
                  .= object
                    [ "uri" .= ("https://maps.google.com/?cid=1" :: String)
                    , "title" .= ("Heaven" :: String)
                    , "placeId" .= ("places/123" :: String)
                    ]
              ]
          metadata = metadataOf chunk [toJSON (0.95 :: Double)] (toJSON ([] :: [String]))
      map citationExtras (translateGroundingMetadataToCitations metadata)
        `shouldBe` [ Map.singleton
                       "google_ai_metadata"
                       ( object
                           [ "web_search_queries" .= ([] :: [String])
                           , "grounding_chunk_index" .= (0 :: Int)
                           , "confidence_scores" .= [0.95 :: Double]
                           , "place_id" .= ("places/123" :: String)
                           ]
                       )
                   ]
      map citationUrl (translateGroundingMetadataToCitations metadata)
        `shouldBe` [Just "https://maps.google.com/?cid=1"]

    it "translates string content with a missing tool call, WAV audio and citations" $ do
      let view =
            MessageView
              { viewContent = String "Test response"
              , viewToolCalls =
                  [object ["id" .= ("call_1" :: String), "name" .= ("f" :: String), "args" .= object []]]
              , viewToolCallChunks =
                  [object ["id" .= ("call_1" :: String), "index" .= (0 :: Int)]]
              , viewInvalidToolCalls = []
              , viewAdditionalKwargs = Map.singleton "audio" (String "abc")
              , viewResponseMetadata =
                  Map.singleton
                    "grounding_metadata"
                    ( metadataOf
                        (object ["web" .= object ["uri" .= ("https://example.com" :: String)]])
                        []
                        (toJSON ([] :: [String]))
                    )
              , viewChunkPosition = Nothing
              , viewIsChunk = False
              }
      case translateGenAIStringContent view of
        Just [TextBlock text, ToolCallBlock call, AudioBlock audio] -> do
          map citationUrl [c | CitationAnnotation c <- textBlockAnnotations text]
            `shouldBe` [Just "https://example.com"]
          toolCallBlockIndex call `shouldBe` Just (BlockIndexText "lc_tc_0")
          audioBlockMimeType audio `shouldBe` Just "audio/wav"
          audioBlockBase64 audio `shouldBe` Just "YWJj"
        other -> expectationFailure ("unexpected blocks: " <> show other)

    it "preserves image indices 0 and 1 and mints lc_tc_0 and lc_tc_1" $ do
      let image index =
            object
              [ "type" .= ("image_url" :: String)
              , "image_url" .= object ["url" .= ("data:image/png;base64,AAAA" :: String)]
              , "index" .= (index :: Int)
              ]
          imageView = listView [image 0, image 1]
          call callId = object ["id" .= (callId :: String), "name" .= ("f" :: String), "args" .= object []]
          chunk callId index = object ["id" .= (callId :: String), "index" .= (index :: Int)]
          toolView =
            (listView [])
              { viewContent = String ""
              , viewToolCalls = [call "a", call "b"]
              , viewToolCallChunks = [chunk "a" 0, chunk "b" 1]
              }
      fmap (map imageBlockIndex . imagesOf) (translateGenAIListContent imageView)
        `shouldBe` Just [Just (BlockIndexInt 0), Just (BlockIndexInt 1)]
      fmap (map imageBlockMimeType . imagesOf) (translateGenAIListContent imageView)
        `shouldBe` Just [Just "image/png", Just "image/png"]
      fmap (map toolCallBlockIndex . callsOf) (translateGenAIStringContent toolView)
        `shouldBe` Just [Just (BlockIndexText "lc_tc_0"), Just (BlockIndexText "lc_tc_1")]

    it "invents no index and wraps unknown items as non-standard" $ do
      let unknown = object ["type" .= ("mystery" :: String)]
          view = listView [unknown, String "plain", Number 3]
      case translateGenAIListContent view of
        Just [NonStandardBlock a, TextBlock t, NonStandardBlock b] -> do
          nonStandardBlockValue a `shouldBe` unknown
          nonStandardBlockIndex a `shouldBe` Nothing
          textBlockText t `shouldBe` "plain"
          textBlockIndex t `shouldBe` Nothing
          nonStandardBlockValue b `shouldBe` Number 3
        other -> expectationFailure ("unexpected blocks: " <> show other)

    it "converts raw base64, function_call, file_data and thinking items" $ do
      let items =
            [ object ["type" .= ("image_url" :: String), "image_url" .= object ["url" .= ("QUJD" :: String)], "index" .= (2 :: Int)]
            , object ["type" .= ("function_call" :: String), "name" .= ("f" :: String), "args" .= object [], "id" .= ("c1" :: String)]
            , object ["type" .= ("file_data" :: String), "file_uri" .= ("gs://b/f" :: String), "mime_type" .= ("application/pdf" :: String)]
            , object ["type" .= ("thinking" :: String), "thinking" .= ("hm" :: String), "signature" .= ("sig" :: String)]
            , object ["type" .= ("text" :: String), "text" .= ("hi" :: String)]
            ]
      case translateGenAIListContent (listView items) of
        Just [ImageBlock img, ToolCallBlock call, FileBlock file, ReasoningBlock reasoning, TextBlock text] -> do
          imageBlockBase64 img `shouldBe` Just "QUJD"
          imageBlockMimeType img `shouldBe` Nothing
          imageBlockIndex img `shouldBe` Just (BlockIndexInt 2)
          toolCallBlockId call `shouldBe` Just "c1"
          fileBlockUrl file `shouldBe` Just "gs://b/f"
          fileBlockMimeType file `shouldBe` Just "application/pdf"
          reasoningBlockReasoning reasoning `shouldBe` Just "hm"
          reasoningBlockExtras reasoning `shouldBe` Map.singleton "signature" (String "sig")
          textBlockText text `shouldBe` "hi"
        other -> expectationFailure ("unexpected blocks: " <> show other)

    it "maps executable_code and code_execution_result to a server call and result" $ do
      let items =
            [ object ["type" .= ("executable_code" :: String), "executable_code" .= ("print(1)" :: String), "id" .= ("s1" :: String)]
            , object ["type" .= ("code_execution_result" :: String), "outcome" .= (1 :: Int), "code_execution_result" .= ("1" :: String), "tool_call_id" .= ("s1" :: String)]
            , object ["type" .= ("code_execution_result" :: String), "outcome" .= (2 :: Int)]
            ]
      case translateGenAIListContent (listView items) of
        Just [ServerToolCallBlock call, ServerToolResultBlock ok, ServerToolResultBlock bad] -> do
          serverToolCallBlockName call `shouldBe` "code_interpreter"
          serverToolCallBlockArgs call
            `shouldBe` object ["code" .= ("print(1)" :: String), "language" .= ("python" :: String)]
          serverToolResultBlockStatus ok `shouldBe` ServerToolStatusSuccess
          serverToolResultBlockOutput ok `shouldBe` Just (String "1")
          serverToolResultBlockStatus bad `shouldBe` ServerToolStatusError
        other -> expectationFailure ("unexpected blocks: " <> show other)

    it "appends a refusal for finish_reason SAFETY" $ do
      let view =
            (listView [])
              { viewContent = String ""
              , viewResponseMetadata = Map.singleton "finish_reason" (String "SAFETY")
              }
      fmap (map refusalBlockRefusal . refusalsOf) (translateGenAIStringContent view)
        `shouldBe` Just [""]
      fmap (map refusalBlockExtras . refusalsOf) (translateGenAIStringContent view)
        `shouldBe` Just [Map.singleton "finish_reason" (String "SAFETY")]
      fmap length (translateGenAIStringContent view) `shouldBe` Just 1

    it "appends a refusal for a prompt-feedback block reason and ignores the unspecified one" $ do
      let feedback reason =
            (listView [String "x"])
              { viewResponseMetadata =
                  Map.fromList
                    [ ("prompt_feedback", object ["block_reason" .= (reason :: String)])
                    , ("finish_message", String "nope")
                    ]
              }
      fmap (map refusalBlockRefusal . refusalsOf) (translateGenAIListContent (feedback "OTHER"))
        `shouldBe` Just ["nope"]
      fmap (map refusalBlockRefusal . refusalsOf)
        (translateGenAIListContent (feedback "BLOCK_REASON_UNSPECIFIED"))
        `shouldBe` Just []

    it "gives no text block for empty string content" $ do
      let view =
            MessageView (String "") [] [] [] Map.empty Map.empty Nothing False
      translateGenAIStringContent view `shouldBe` Just []

    it "yields no citation for empty metadata or an out-of-range chunk" $ do
      translateGroundingMetadataToCitations (object []) `shouldBe` []
      let metadata =
            object
              [ "grounding_supports"
                  .= [object ["grounding_chunk_indices" .= [3 :: Int]]]
              ]
      translateGroundingMetadataToCitations metadata `shouldBe` []
