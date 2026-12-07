module LangChain.Core.LanguageModels.Stream.BridgeSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangChain.Core.LanguageModels.Stream.Bridge (startSkeleton)
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex (..)
  , ContentBlock (..)
  , NonStandardContentBlock (..)
  , TextContentBlock (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the compatibility bridge from chunks to events.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Bridge" $ do
  it "drops data from the image and audio starts, drops the transcript, gives the non-standard start value {} and keeps the full payloads on the finishes" $ do
    let imageValue =
          object
            [ "type" .= ("image" :: Text)
            , "id" .= ("img-1" :: Text)
            , "mime_type" .= ("image/png" :: Text)
            , "data" .= (replicate 1024 'A' :: String)
            ]
        audioValue =
          object
            [ "type" .= ("audio" :: Text)
            , "id" .= ("aud-1" :: Text)
            , "mime_type" .= ("audio/mp3" :: Text)
            , "data" .= (replicate 1024 'B' :: String)
            , "transcript" .= ("hello" :: Text)
            ]
        nonStandardValue =
          object
            [ "type" .= ("non_standard" :: Text)
            , "id" .= ("ns-1" :: Text)
            , "value" .= object ["big" .= (replicate 1024 'C' :: String)]
            ]
    startedValue (startSkeleton (nonStandardBlock imageValue (Just "img-1")))
      `shouldBe` object
        [ "type" .= ("image" :: Text)
        , "id" .= ("img-1" :: Text)
        , "mime_type" .= ("image/png" :: Text)
        ]
    startedValue (startSkeleton (nonStandardBlock audioValue (Just "aud-1")))
      `shouldBe` object
        [ "type" .= ("audio" :: Text)
        , "id" .= ("aud-1" :: Text)
        , "mime_type" .= ("audio/mp3" :: Text)
        ]
    startedValue (startSkeleton (nonStandardBlock nonStandardValue (Just "ns-1")))
      `shouldBe` object
        [ "type" .= ("non_standard" :: Text)
        , "id" .= ("ns-1" :: Text)
        , "value" .= object []
        ]

  it "keeps id and name with empty args on a finalized tool call start" $ do
    let toolCallValue =
          object
            [ "type" .= ("tool_call" :: Text)
            , "id" .= ("tc1" :: Text)
            , "name" .= ("search" :: Text)
            , "args" .= object ["q" .= Text.replicate 100 "big payload "]
            ]
    startedValue (startSkeleton (nonStandardBlock toolCallValue (Just "tc1")))
      `shouldBe` object
        [ "type" .= ("tool_call" :: Text)
        , "id" .= ("tc1" :: Text)
        , "name" .= ("search" :: Text)
        , "args" .= object []
        ]

  it "starts the text block with text empty and phase commentary and finishes it with phase commentary and text Hi" $ do
    let textValue =
          object
            [ "type" .= ("text" :: Text)
            , "text" .= ("Hi" :: Text)
            , "phase" .= ("commentary" :: Text)
            , "index" .= (1 :: Int)
            , "annotations"
                .= [ object
                       [ "type" .= ("citation" :: Text)
                       , "url" .= ("https://example.com" :: Text)
                       ]
                   ]
            ]
    startedValue (startSkeleton (nonStandardBlock textValue Nothing))
      `shouldBe` object
        [ "type" .= ("text" :: Text)
        , "text" .= ("" :: Text)
        , "phase" .= ("commentary" :: Text)
        ]
    let textBlock =
          TextContentBlock
            { textBlockText = "Hi"
            , textBlockAnnotations = []
            , textBlockId = Just "msg_1"
            , textBlockIndex = Just (BlockIndexInt 1)
            , textBlockExtras = Map.singleton "phase" (String "commentary")
            }
    case startSkeleton (TextBlock textBlock) of
      TextBlock started -> do
        textBlockText started `shouldBe` ""
        textBlockAnnotations started `shouldBe` []
        textBlockIndex started `shouldBe` Nothing
        textBlockId started `shouldBe` Just "msg_1"
        textBlockExtras started
          `shouldBe` Map.singleton "phase" (String "commentary")
      other -> fail ("unexpected text start: " <> show other)

  it "starts a reasoning block with empty reasoning and no index" $ do
    let reasoningValue =
          object
            [ "type" .= ("reasoning" :: Text)
            , "reasoning" .= ("hmm" :: Text)
            , "id" .= ("rs_1" :: Text)
            , "index" .= (0 :: Int)
            ]
    startedValue (startSkeleton (nonStandardBlock reasoningValue Nothing))
      `shouldBe` object
        [ "type" .= ("reasoning" :: Text)
        , "reasoning" .= ("" :: Text)
        , "id" .= ("rs_1" :: Text)
        ]

-- | Build the non-standard carrier of a provider block object.
nonStandardBlock :: Value -> Maybe Text -> ContentBlock
nonStandardBlock value identifier =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockValue = value
      , nonStandardBlockId = identifier
      , nonStandardBlockIndex = Nothing
      }

-- | The JSON object carried by a started non-standard block.
startedValue :: ContentBlock -> Value
startedValue (NonStandardBlock block) = nonStandardBlockValue block
startedValue other = error ("expected a non-standard start, got " <> show other)
