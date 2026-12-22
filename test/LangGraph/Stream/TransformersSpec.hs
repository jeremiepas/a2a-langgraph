module LangGraph.Stream.TransformersSpec (spec) where

import Control.Exception (ErrorCall (..), toException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (sortOn)
import qualified Data.Map as Map
import Data.Text (Text)
import Data.Typeable (Typeable)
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
  , updatesTransformer
  , customTransformer
  , checkpointsTransformer
  , debugTransformer
  , tasksTransformer
  , MessageStream (..)
  , messagesTransformer
  )
import LangGraph.Stream.Types
  ( MessageChunk (..)
  , Namespace (..)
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

subscribeNamed :: Typeable a => Text -> StreamTransformer mux -> IO (IO (ChannelRead a))
subscribeNamed name tr = do
  projections <- stInit tr
  case Map.lookup name projections >>= projectionChannel of
    Just ch -> channelSubscribe ch
    Nothing -> expectationFailure ("no projection " <> show name) >> pure (pure ChannelEmpty)

partEv :: [Text] -> PartPayload -> IO ProtocolEvent
partEv ns p = convertToProtocolEvent (StreamPart (Namespace ns) p)

spec :: Spec
spec = describe "LangGraph.Stream.Transformers" $ do
  describe "updatesTransformer" $ do
    it "keeps one part per node, in order, at the run's own scope" $ do
      tr <- updatesTransformer (Namespace [])
      pull <- subscribeNamed "updates" tr
      let a = Map.fromList [("node_a", state "xA")]
          b = Map.fromList [("node_b", state "xAB")]
      k1 <- stProcess tr =<< partEv [] (PayloadUpdates a)
      k2 <- stProcess tr =<< partEv [] (PayloadUpdates b)
      k3 <- stProcess tr =<< partEv ["sub:1"] (PayloadUpdates (Map.fromList [("n", state "c")]))
      (k1, k2, k3) `shouldBe` (True, True, True)
      items <- drain pull
      items `shouldBe` [a, b]
      stModes tr `shouldBe` [StreamUpdates]

  describe "checkpointsTransformer" $ do
    it "captures a snapshot payload with its field set at the own scope" $ do
      tr <- checkpointsTransformer (Namespace [])
      pull <- subscribeNamed "checkpoints" tr
      let snap =
            Aeson.object
              [ ("config", Aeson.Null), ("metadata", Aeson.Null), ("values", state "x")
              , ("next", Aeson.toJSON ([] :: [Text])), ("parent_config", Aeson.Null)
              , ("tasks", Aeson.toJSON ([] :: [Text]))
              ]
      k1 <- stProcess tr =<< partEv [] (PayloadCheckpoints snap)
      k2 <- stProcess tr =<< partEv ["sub:1"] (PayloadCheckpoints Aeson.Null)
      (k1, k2) `shouldBe` (True, True)
      items <- drain pull
      items `shouldBe` [snap]
      case items of
        [Aeson.Object o] ->
          map fst (sortOn fst (KeyMap.toList o))
            `shouldBe` ["config", "metadata", "next", "parent_config", "tasks", "values"]
        _ -> expectationFailure "expected one object"
      stModes tr `shouldBe` [StreamCheckpoints]

    it "exists and stays empty without a checkpointer" $ do
      tr <- checkpointsTransformer (Namespace [])
      pull <- subscribeNamed "checkpoints" tr
      _ <- stProcess tr =<< partEv [] (PayloadUpdates (Map.fromList [("n", state "x")]))
      items <- drain pull :: IO [Value]
      items `shouldBe` []

    it "ignores a values event" $ do
      tr <- checkpointsTransformer (Namespace [])
      pull <- subscribeNamed "checkpoints" tr
      k <- stProcess tr =<< valuesEv [] (state "x") []
      k `shouldBe` True
      items <- drain pull :: IO [Value]
      items `shouldBe` []

  describe "debugTransformer" $ do
    it "captures envelopes of the three types at the own scope" $ do
      tr <- debugTransformer (Namespace [])
      pull <- subscribeNamed "debug" tr
      let env ty = Aeson.object [("step", Aeson.Number 1), ("timestamp", Aeson.Number 0), ("type", Aeson.String ty), ("payload", Aeson.object [])]
          envs = map env ["checkpoint", "task", "task_result"]
      mapM_ (\e -> stProcess tr =<< partEv [] (PayloadDebug e)) envs
      _ <- stProcess tr =<< partEv ["sub:1"] (PayloadDebug (env "task"))
      items <- drain pull
      items `shouldBe` envs
      stModes tr `shouldBe` [StreamDebug]

    it "ignores a values event" $ do
      tr <- debugTransformer (Namespace [])
      pull <- subscribeNamed "debug" tr
      _ <- stProcess tr =<< valuesEv [] (state "x") []
      items <- drain pull :: IO [Value]
      items `shouldBe` []

  describe "tasksTransformer" $ do
    it "captures start and result payloads at the own scope" $ do
      tr <- tasksTransformer (Namespace [])
      pull <- subscribeNamed "tasks" tr
      let start = Aeson.object [("id", "t1"), ("name", "node_a"), ("input", state "x"), ("triggers", Aeson.toJSON ["start:node_a" :: Text])]
          result = Aeson.object [("id", "t1"), ("name", "node_a"), ("error", Aeson.Null), ("interrupts", Aeson.toJSON ([] :: [Text])), ("result", Aeson.object [])]
      mapM_ (\p -> stProcess tr =<< partEv [] (PayloadTasks p)) [start, result]
      _ <- stProcess tr =<< partEv ["sub:1"] (PayloadTasks start)
      items <- drain pull
      items `shouldBe` [start, result]
      stModes tr `shouldBe` [StreamTasks]

    it "ignores a values event" $ do
      tr <- tasksTransformer (Namespace [])
      pull <- subscribeNamed "tasks" tr
      _ <- stProcess tr =<< valuesEv [] (state "x") []
      items <- drain pull :: IO [Value]
      items `shouldBe` []

  describe "customTransformer" $ do
    it "captures root payloads and ignores subgraph payloads" $ do
      tr <- customTransformer (Namespace [])
      pull <- subscribeNamed "custom" tr
      let p1 = Aeson.object [("status", Aeson.String "processing")]
          p2 = Aeson.object [("status", Aeson.String "done")]
      mapM_ (\(ns, v) -> stProcess tr =<< partEv ns (PayloadCustom v))
        [([], p1), ([], p2), (["subgraph:abc"], Aeson.object [("from", Aeson.String "child")])]
      items <- drain pull
      items `shouldBe` [p1, p2]

    it "preserves a string, a number and a list payload" $ do
      tr <- customTransformer (Namespace [])
      pull <- subscribeNamed "custom" tr
      let payloads = [Aeson.String "hello", Aeson.Number 42, Aeson.toJSON [1 :: Int, 2, 3]]
      kept <- mapM (\v -> stProcess tr =<< partEv [] (PayloadCustom v)) payloads
      kept `shouldBe` [True, True, True]
      items <- drain pull
      items `shouldBe` payloads
      stModes tr `shouldBe` [StreamCustom]

  describe "messagesTransformer" $ do
    let meta rid = Aeson.object [("run_id", Aeson.String rid), ("langgraph_node", "agent")]
        msgEv ns rid payload = partEv ns (PayloadMessages (MessageDelta payload) (meta rid))
        startP role mid = Aeson.object [("event", "message-start"), ("role", role), ("message_id", mid)]
        deltaP t = Aeson.object [("event", "content-block-delta"), ("delta", Aeson.object [("type", "text"), ("text", t)])]
        finishP = Aeson.object [("event", "message-finish")]
        feed tr = mapM_ (\e -> e >>= stProcess tr)

    it "pushes the handle on start, before the message finishes" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "run-1" (startP "ai" "run-1")]
      items <- drain pull
      case items of
        [h] -> do
          msgId h `shouldBe` Just "run-1"
          msgNode h `shouldBe` Just "agent"
          msgComplete h >>= (`shouldBe` False)
        _ -> expectationFailure "expected one handle"
      stModes tr `shouldBe` [StreamMessages]

    it "creates no handle for the tool role" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "t1" (startP "tool" "t1"), msgEv [] "t1" (deltaP "x"), msgEv [] "t1" finishP]
      items <- drain pull :: IO [MessageStream]
      length items `shouldBe` 0

    it "ignores a chunk with no preceding start" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "ghost" (deltaP "x"), msgEv [] "ghost" finishP]
      items <- drain pull :: IO [MessageStream]
      length items `shouldBe` 0

    it "turns a whole message into a complete handle" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      let whole = Aeson.object [("id", "msg-abc"), ("type", "ai"), ("content", "hardcoded")]
      feed tr [partEv [] (PayloadMessages (MessageWhole whole) (meta "r"))]
      items <- drain pull
      case items of
        [h] -> do
          msgId h `shouldBe` Just "msg-abc"
          msgOutput h >>= (`shouldBe` Just "hardcoded")
          msgComplete h >>= (`shouldBe` True)
        _ -> expectationFailure "expected one handle"

    it "keeps two concurrent runs apart" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr
        [ msgEv [] "run-a" (startP "ai" "run-a")
        , msgEv [] "run-b" (startP "ai" "run-b")
        , msgEv [] "run-a" (deltaP "aa")
        , msgEv [] "run-b" (deltaP "bb")
        , msgEv [] "run-a" (deltaP "aa")
        , msgEv [] "run-b" (deltaP "bb")
        , msgEv [] "run-a" finishP
        , msgEv [] "run-b" finishP
        ]
      items <- drain pull
      outs <- mapM msgOutput items
      map msgId items `shouldBe` [Just "run-a", Just "run-b"]
      outs `shouldBe` [Just "aaaa", Just "bbbb"]

    it "streams chunks and text deltas of one handle" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "r" (startP "ai" "r")]
      [h] <- drain pull
      pc <- channelSubscribe (msgChunks h)
      pd <- channelSubscribe (msgTextDeltas h)
      feed tr [msgEv [] "r" (deltaP "he"), msgEv [] "r" (deltaP "llo"), msgEv [] "r" finishP]
      chunks <- drain pc
      deltas <- drain pd
      length chunks `shouldBe` 2
      deltas `shouldBe` ["he", "llo"]
      msgOutput h >>= (`shouldBe` Just "hello")
      msgComplete h >>= (`shouldBe` True)

    it "drops a part of a subgraph namespace" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      k <- stProcess tr =<< msgEv ["sub:1"] "r" (startP "ai" "r")
      k `shouldBe` True
      items <- drain pull :: IO [MessageStream]
      length items `shouldBe` 0

    it "fails every open handle when the run fails" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "r" (startP "ai" "r")]
      [h] <- drain pull
      pc <- channelSubscribe (msgChunks h)
      stFail tr (toException (ErrorCall "boom"))
      msgError h >>= (`shouldBe` Just "boom")
      msgComplete h >>= (`shouldBe` True)
      msgOutput h >>= (`shouldBe` Nothing)
      r <- try pc
      case r of
        Left (ErrorCall m) -> m `shouldBe` "boom"
        Right _ -> expectationFailure "expected the chunk stream to raise"

    it "completes open handles when the run ends normally" $ do
      tr <- messagesTransformer (Namespace [])
      pull <- subscribeNamed "messages" tr
      feed tr [msgEv [] "r" (startP "ai" "r"), msgEv [] "r" (deltaP "hi")]
      [h] <- drain pull
      stFinalize tr
      msgOutput h >>= (`shouldBe` Just "hi")
      msgComplete h >>= (`shouldBe` True)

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
