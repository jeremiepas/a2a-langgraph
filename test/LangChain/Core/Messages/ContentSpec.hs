module LangChain.Core.Messages.ContentSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
import Test.Hspec (Spec, describe, it, shouldBe)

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

-- | Round-trip every block kind through the reader and the writer.
roundTrips :: Value -> Value
roundTrips = contentBlockToValue . contentBlockFromValue

-- | One value of every arm of the block sum.
blocks :: [ContentBlock]
blocks = map (contentBlockFromValue . snd) blockObjects

spec :: Spec
spec = describe "LangChain.Core.Messages.Content" $ do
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
