module LangGraph.Stream.TransformersSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Map as Map
import Data.Text (Text)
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
import LangGraph.Stream.Transformers
  ( ValuesTracker (..)
  , newValuesTransformer
  , valuesTransformer
  )
import LangGraph.Stream.Types
  ( Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  , convertToProtocolEvent
  )
import LangGraph.Types (Interrupt (..), StreamMode (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

state :: Text -> Value
state t = Aeson.object [("value", Aeson.String t)]

valuesEv :: [Text] -> Value -> [Interrupt] -> IO ProtocolEvent
valuesEv ns v ints = convertToProtocolEvent (StreamPart (Namespace ns) (PayloadValues v ints))

subscribeValues :: StreamTransformer mux -> IO (IO (ChannelRead Value))
subscribeValues tr = do
  projections <- stInit tr
  case Map.lookup "values" projections >>= projectionChannel of
    Just ch -> channelSubscribe ch
    Nothing -> expectationFailure "no values projection" >> pure (pure ChannelEmpty)

drain :: IO (ChannelRead a) -> IO [a]
drain pull = do
  r <- pull
  case r of
    ChannelItem x -> (x :) <$> drain pull
    _ -> pure []

spec :: Spec
spec = describe "LangGraph.Stream.Transformers" $
  describe "valuesTransformer" $ do
    it "captures the run's own scope and leaves subgraph parts out" $ do
      (tracker, tr) <- newValuesTransformer (Namespace [])
      pull <- subscribeValues tr
      k1 <- stProcess tr =<< valuesEv [] (state "root") []
      k2 <- stProcess tr =<< valuesEv ["sub:1"] (state "child") []
      (k1, k2) `shouldBe` (True, True)
      items <- drain pull
      items `shouldBe` [state "root"]
      valuesLatest tracker >>= (`shouldBe` Just (state "root"))

    it "captures a subgraph scope at its own namespace only" $ do
      (tracker, tr) <- newValuesTransformer (Namespace ["sub:1"])
      pull <- subscribeValues tr
      _ <- stProcess tr =<< valuesEv [] (state "root") []
      _ <- stProcess tr =<< valuesEv ["sub:1"] (state "child") []
      items <- drain pull
      items `shouldBe` [state "child"]
      valuesLatest tracker >>= (`shouldBe` Just (state "child"))

    it "ends on the final state after two steps, with no interrupt" $ do
      (tracker, tr) <- newValuesTransformer (Namespace [])
      pull <- subscribeValues tr
      mapM_ (\t -> stProcess tr =<< valuesEv [] (state t) []) ["x", "xA", "xAB"]
      items <- drain pull
      items `shouldBe` [state "x", state "xA", state "xAB"]
      valuesLatest tracker >>= (`shouldBe` Just (state "xAB"))
      valuesInterrupted tracker >>= (`shouldBe` False)
      valuesInterrupts tracker >>= (`shouldBe` [])

    it "accumulates the interrupt flag and payloads" $ do
      (tracker, tr) <- newValuesTransformer (Namespace [])
      let i1 = Interrupt (Aeson.String "pause") (Just "i1") Nothing
          i2 = Interrupt (Aeson.String "again") Nothing Nothing
      _ <- stProcess tr =<< valuesEv [] (state "x") []
      valuesInterrupted tracker >>= (`shouldBe` False)
      _ <- stProcess tr =<< valuesEv [] (state "x") [i1]
      _ <- stProcess tr =<< valuesEv ["sub:1"] (state "c") [i2]
      _ <- stProcess tr =<< valuesEv [] (state "x") [i2]
      valuesInterrupted tracker >>= (`shouldBe` True)
      valuesInterrupts tracker >>= (`shouldBe` [i1, i2])

    it "requests the values mode and keeps the event in the main log" $ do
      mux <- newStreamMux (Namespace []) [valuesTransformer]
      muxRequestedModes mux `shouldBe` [StreamValues]
      Map.keys (muxProjections mux) `shouldBe` ["values"]
      pullLog <- channelSubscribe (muxLog mux)
      ev <- valuesEv [] (state "x") []
      kept <- muxPush mux ev
      kept `shouldBe` True
      logged <- drain pullLog
      map eventSeq logged `shouldBe` [Just 1]
