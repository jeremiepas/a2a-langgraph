module LangGraph.Prebuilt.ToolCallSpec (spec) where

import Control.Exception (ErrorCall (..), toException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Prebuilt.ToolCall
   ( ToolCallStream (..)
   , tcId
   , tcName
   , tcInput
   , tcDeltas
   , tcOutput
   , tcError
   , tcComplete
   , toolCallTransformer
   )
import LangGraph.Stream.Channel (ChannelRead (..), channelSubscribe)
import LangGraph.Stream.Mux
   ( StreamTransformer (..)
   , muxLog
   , muxProjections
   , muxPush
   , muxRequestedModes
   , newStreamMux
   , projectionChannel
   )
import LangGraph.Stream.Types
   ( EventData (..)
   , Namespace (..)
   , PartPayload (..)
   , ProtocolEvent (..)
   , StreamPart (..)
   , convertToProtocolEvent
   )
import LangGraph.Types (StreamMode (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A @tool-start@ payload, as a JSON object with the @tools@ discriminator.
startPayload :: Text -> Text -> Value -> Value
startPayload tcid name input =
  Aeson.object
    [ ("event", "tool-start")
    , ("tool_call_id", Aeson.String tcid)
    , ("name", Aeson.String name)
    , ("args", input)
    ]

-- | A @tool-output-delta@ payload carrying the tool-call identifier.
deltaPayload :: Text -> Value
deltaPayload tcid =
  Aeson.object
    [ ("event", "tool-output-delta")
    , ("tool_call_id", Aeson.String tcid)
    , ("message", Aeson.object [])
    ]

-- | A @tool-finish@ payload carrying the tool-call identifier and a result.
finishPayload :: Text -> Value -> Value
finishPayload tcid result =
  Aeson.object
    [ ("event", "tool-finish")
    , ("tool_call_id", Aeson.String tcid)
    , ("message", result)
    ]

-- | A @tool-error@ payload carrying the tool-call identifier and a message.
errorPayload :: Text -> Text -> Value
errorPayload tcid msg =
  Aeson.object
    [ ("event", "tool-error")
    , ("tool_call_id", Aeson.String tcid)
    , ("message", Aeson.String msg)
    ]

partEv :: [Text] -> PartPayload -> IO ProtocolEvent
partEv ns p = convertToProtocolEvent (StreamPart (Namespace ns) p)

-- | Build a tool-call transformer for the run's own scope and subscribe to its
-- @tool_calls@ projection.
subscribeToolCalls :: StreamTransformer mux -> IO (IO (ChannelRead ToolCallStream))
subscribeToolCalls tr = do
  projections <- stInit tr
  case Map.lookup "tool_calls" projections >>= projectionChannel of
    Just ch -> channelSubscribe ch
    Nothing -> expectationFailure "no tool_calls projection" >> pure (pure ChannelEmpty)

drain :: IO (ChannelRead a) -> IO [a]
drain pull = do
  r <- pull
  case r of
    ChannelItem x -> (x :) <$> drain pull
    _ -> pure []

spec :: Spec
spec = describe "LangGraph.Prebuilt.ToolCall" $ do
  let feed tr = mapM_ (\e -> e >>= stProcess tr)
      eventSeq ev = case eventData ev of
            EventPart _ -> Just 1
            _ -> Nothing
  describe "toolCallTransformer" $ do
    it "exposes the tool_calls mode and requests the tools mode" $ do
      tr <- toolCallTransformer (Namespace [])
      stModes tr `shouldBe` [StreamTools]
      stNative tr `shouldBe` True

    it "pushes a handle on tool-start, before it finishes" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      ev <- partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))
      kept <- stProcess tr ev
      kept `shouldBe` True
      items <- drain pull
      case items of
        [h] -> do
          tcId h `shouldBe` "call-1"
          tcName h `shouldBe` "get_weather"
          tcInput h `shouldBe` Just (Aeson.String "Paris")
          tcComplete h >>= (`shouldBe` False)
        _ -> expectationFailure "expected one handle"

    it "pushes the raw payload to the delta channel on output-delta" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr [partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))]
      [h] <- drain pull
      pc <- channelSubscribe (tcDeltas h)
      feed tr [partEv [] (PayloadTools (deltaPayload "call-1"))]
      items <- drain pc
      length items `shouldBe` 1
      case items of
        [Aeson.Object o] -> do
          let actual :: [(KeyMap.Key, Aeson.Value)] = KeyMap.toList o
          let expected :: [(KeyMap.Key, Aeson.Value)] =
                [ ("event", Aeson.String "tool-output-delta")
                , ("message", Aeson.object [])
                , ("tool_call_id", Aeson.String "call-1")
                ]
          actual `shouldBe` expected
        _ -> expectationFailure "expected one delta"
      tcComplete h >>= (`shouldBe` False)

    it "sets the output and completes on tool-finish" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr
        [ partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))
        , partEv [] (PayloadTools (finishPayload "call-1" (Aeson.object [("content", Aeson.String "sunny")])))
        ]
      [h] <- drain pull
      out <- tcOutput h
      out `shouldBe` Just (Aeson.object [("content", Aeson.String "sunny")])
      tcComplete h >>= (`shouldBe` True)
      tcError h >>= (`shouldBe` Nothing)

    it "sets the error and completes on tool-error" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr [partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))]
      [h] <- drain pull
      feed tr [partEv [] (PayloadTools (errorPayload "call-1" "boom"))]
      err <- tcError h
      err `shouldBe` Just "boom"
      tcComplete h >>= (`shouldBe` True)
      tcOutput h >>= (`shouldBe` Nothing)

    it "ignores a delta with no preceding start" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr [partEv [] (PayloadTools (deltaPayload "ghost"))]
      items <- drain pull :: IO [ToolCallStream]
      length items `shouldBe` 0

    it "keeps two concurrent calls apart by tool-call id" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr
        [ partEv [] (PayloadTools (startPayload "call-a" "get_weather" "Paris"))
        , partEv [] (PayloadTools (startPayload "call-b" "get_weather" "Rome"))
        , partEv [] (PayloadTools (deltaPayload "call-a"))
        , partEv [] (PayloadTools (deltaPayload "call-b"))
        , partEv [] (PayloadTools (finishPayload "call-a" (Aeson.object [("content", Aeson.String "cloudy")])))
        , partEv [] (PayloadTools (finishPayload "call-b" (Aeson.object [("content", Aeson.String "rainy")])))
        ]
      items <- drain pull
      map tcId items `shouldBe` ["call-a", "call-b"]
      outs <- mapM tcOutput items
      outs `shouldBe` [Just (Aeson.object [("content", Aeson.String "cloudy")]), Just (Aeson.object [("content", Aeson.String "rainy")])]

    it "ignores a part of a subgraph namespace" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      k <- stProcess tr =<< partEv ["sub:1"] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))
      k `shouldBe` True
      items <- drain pull :: IO [ToolCallStream]
      length items `shouldBe` 0

    it "turns a whole tool message into a complete handle" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      let whole = Aeson.object [("id", "call-whole"), ("tool_call_id", Aeson.String "call-whole"), ("name", Aeson.String "get_weather"), ("content", Aeson.String "sunny")]
      feed tr [partEv [] (PayloadTools whole)]
      items <- drain pull
      case items of
        [h] -> do
          tcId h `shouldBe` "call-whole"
          tcName h `shouldBe` "get_weather"
          tcOutput h >>= (`shouldBe` Just (Aeson.object [("content", Aeson.String "sunny")]))
          tcComplete h >>= (`shouldBe` True)
        _ -> expectationFailure "expected one handle"

    it "unwraps a tool-message output when the finish carries a message" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr
        [ partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))
        , partEv [] (PayloadTools (finishPayload "call-1" (Aeson.object [("role", Aeson.String "tool"), ("content", Aeson.String "sunny")])))
        ]
      [h] <- drain pull
      tcOutput h >>= (`shouldBe` Just (Aeson.object [("content", Aeson.String "sunny")]))

    it "fails every open handle when the run fails" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr [partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))]
      [h] <- drain pull
      stFail tr (toException (ErrorCall "boom"))
      tcError h >>= (`shouldBe` Just "boom")
      tcComplete h >>= (`shouldBe` True)
      r <- try (drain =<< channelSubscribe (tcDeltas h))
      case r of
        Left (ErrorCall m) -> m `shouldBe` "boom"
        Right _ -> expectationFailure "expected the delta stream to raise"

    it "completes open handles when the run ends normally" $ do
      tr <- toolCallTransformer (Namespace [])
      pull <- subscribeToolCalls tr
      feed tr [partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))]
      [h] <- drain pull
      stFinalize tr
      tcComplete h >>= (`shouldBe` True)

    it "requests the tool_calls projection and keeps the tools event in the main log" $ do
      mux <- newStreamMux (Namespace []) [toolCallTransformer]
      muxRequestedModes mux `shouldBe` [StreamTools]
      Map.keys (muxProjections mux) `shouldBe` ["tool_calls"]
      pullLog <- channelSubscribe (muxLog mux)
      ev <- partEv [] (PayloadTools (startPayload "call-1" "get_weather" "Paris"))
      kept <- muxPush mux ev
      kept `shouldBe` True
      logged <- drain pullLog
      let expected :: [Maybe Int] = map (const (Just 1)) logged
      map eventSeq logged `shouldBe` expected
