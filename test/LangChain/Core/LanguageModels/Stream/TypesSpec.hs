module LangChain.Core.LanguageModels.Stream.TypesSpec (spec) where

import Data.Aeson (decode, encode, object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import LangChain.Core.LanguageModels.Stream.Finish (FinishFields (..))
import LangChain.Core.LanguageModels.Stream.Types
  ( BlockIndex (..)
  , ContentBlock (..)
  , Delta (..)
  , StreamEvent (..)
  , TextContentBlock (..)
  , UsageMetadata (..)
  , streamEventDelta
  , streamEventIndex
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the typed events and deltas of a chat model call.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream.Types" $ do
  it "tags both text deltas with index 0 and yields Hi then ' there' before the final Hi there" $ do
    let hi = ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hi")
        there = ContentBlockDelta (BlockIndexInt 0) (TextDelta " there")
    map streamEventIndex [hi, there]
      `shouldBe` [Just (BlockIndexInt 0), Just (BlockIndexInt 0)]
    map textOf [hi, there] `shouldBe` [Just "Hi", Just " there"]
    catMaybes (map textOf [hi, there]) `shouldBe` ["Hi", " there"]
    mconcat (catMaybes (map textOf [hi, there])) `shouldBe` ("Hi there" :: Text)

  it "matches every arm of the event sum" $ do
    let events =
          [ MessageStart
              { messageStartId = Just "msg-1"
              , messageStartRole = Just "assistant"
              , messageStartMetadata = Map.empty
              }
          , ContentBlockStart (BlockIndexInt 0) sampleBlock
          , ContentBlockDelta (BlockIndexInt 1) (TextDelta "delta")
          , ContentBlockFinish (BlockIndexInt 2) sampleBlock
          , MessageFinish
              { messageFinishMetadata = Map.empty
              , messageFinishUsage = Nothing
              , messageFinishFields = FinishFields Nothing Nothing Nothing
              , messageFinishAdditionalKwargs = Map.empty
              }
          ]
    map streamEventIndex events
      `shouldBe` [Nothing, Just (BlockIndexInt 0), Just (BlockIndexInt 1), Just (BlockIndexInt 2), Nothing]
    map streamEventDelta events
      `shouldBe` [Nothing, Nothing, Just (TextDelta "delta"), Nothing, Nothing]

  it "reads an index from the start, delta and finish arms only" $ do
    let start = ContentBlockStart (BlockIndexInt 0) sampleBlock
        delta = ContentBlockDelta (BlockIndexInt 1) (ReasoningDelta "why")
        finish = ContentBlockFinish (BlockIndexInt 2) sampleBlock
        messageStart =
          MessageStart
            { messageStartId = Nothing
            , messageStartRole = Nothing
            , messageStartMetadata = Map.empty
            }
        messageFinish =
          MessageFinish
            { messageFinishMetadata = Map.empty
            , messageFinishUsage = Nothing
            , messageFinishFields = FinishFields Nothing Nothing Nothing
            , messageFinishAdditionalKwargs = Map.empty
            }
    streamEventIndex start `shouldBe` Just (BlockIndexInt 0)
    streamEventIndex delta `shouldBe` Just (BlockIndexInt 1)
    streamEventIndex finish `shouldBe` Just (BlockIndexInt 2)
    streamEventIndex messageStart `shouldBe` Nothing
    streamEventIndex messageFinish `shouldBe` Nothing

  it "carries every delta arm unchanged" $ do
    let deltas =
          [ TextDelta "text"
          , ReasoningDelta "reasoning"
          , ToolCallArgsDelta "{\"path\": "
          , DataDelta (toJSON ("data" :: Text))
          , BlockSnapshotDelta (Map.fromList [("phase", toJSON ("commentary" :: Text))])
          , LegacyBlockDelta sampleBlock
          ]
        events =
          zipWith
            (\position delta -> ContentBlockDelta (BlockIndexInt position) delta)
            [0 ..]
            deltas
    map streamEventDelta events `shouldBe` map Just deltas
    map streamEventIndex events
      `shouldBe` map (Just . BlockIndexInt) [0 .. length deltas - 1]

  it "does not report a data delta as text or reasoning" $ do
    let event = ContentBlockDelta (BlockIndexInt 1) (DataDelta (toJSON ("payload" :: Text)))
        unexpected delta =
          expectationFailure ("unexpected delta from a data delta: " <> show delta)
    case streamEventDelta event of
      Just (TextDelta value) -> unexpected (TextDelta value)
      Just (ReasoningDelta value) -> unexpected (ReasoningDelta value)
      Just (DataDelta value) -> value `shouldBe` toJSON ("payload" :: Text)
      other -> unexpected other

  it "round-trips a text delta event with the event name, index and delta kind" $ do
    let event = ContentBlockDelta (BlockIndexInt 0) (TextDelta "Hi")
        document =
          object
            [ "event" .= ("content-block-delta" :: Text)
            , "index" .= (0 :: Int)
            , "delta"
                .= object
                  [ "type" .= ("text-delta" :: Text)
                  , "text" .= ("Hi" :: Text)
                  ]
            ]
        documentText =
          "{\"event\":\"content-block-delta\",\"index\":0,\"delta\":{\"type\":\"text-delta\",\"text\":\"Hi\"}}"
    toJSON event `shouldBe` document
    decode documentText `shouldBe` Just event
    decode (encode event) `shouldBe` Just event

  it "round-trips a message finish with usage and finish fields" $ do
    let usage =
          UsageMetadata
            { usageInputTokens = 10
            , usageOutputTokens = 5
            , usageTotalTokens = 15
            , usageInputTokenDetails = Map.empty
            , usageOutputTokenDetails = Map.empty
            }
        event =
          MessageFinish
            { messageFinishMetadata =
                Map.fromList [("model_provider", toJSON ("anthropic" :: Text))]
            , messageFinishUsage = Just usage
            , messageFinishFields = FinishFields (Just "stop") (Just "stop") Nothing
            , messageFinishAdditionalKwargs = Map.empty
            }
        document =
          object
            [ "event" .= ("message-finish" :: Text)
            , "usage"
                .= object
                  [ "input_tokens" .= (10 :: Int)
                  , "output_tokens" .= (5 :: Int)
                  , "total_tokens" .= (15 :: Int)
                  ]
            , "metadata" .= object ["model_provider" .= ("anthropic" :: Text)]
            , "finish_reason" .= ("stop" :: Text)
            , "normalized_finish_reason" .= ("stop" :: Text)
            ]
    toJSON event `shouldBe` document
    decode (encode event) `shouldBe` Just event

-- | The text carried by an event, when the event is a text delta.
textOf :: StreamEvent -> Maybe Text
textOf event = case streamEventDelta event of
  Just (TextDelta text) -> Just text
  _ -> Nothing

-- | A text block used for the start and finish arms.
sampleBlock :: ContentBlock
sampleBlock =
  TextBlock
    TextContentBlock
      { textBlockText = "block"
      , textBlockAnnotations = []
      , textBlockId = Just "block-1"
      , textBlockIndex = Just (BlockIndexInt 0)
      , textBlockExtras = Map.empty
      }
