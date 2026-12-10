module LangChain.Core.Messages.Content.GoogleGenAISpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , AudioContentBlock (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.GoogleGenAI
  ( translateGenAIStringContent
  , translateGroundingMetadataToCitations
  )
import LangChain.Core.Messages.Content.Translate (MessageView (..))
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

spec :: Spec
spec =
  describe "LangChain.Core.Messages.Content.GoogleGenAI" $ do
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
