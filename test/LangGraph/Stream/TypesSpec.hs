{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Stream.TypesSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map as Map
import Data.String (fromString)
import Data.Text (Text)
import LangGraph.Stream.Types
import LangGraph.Types (Interrupt (..), StreamMode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | Read one field of a JSON object.
field :: Text -> Aeson.Value -> Maybe Aeson.Value
field name (Aeson.Object o) = KeyMap.lookup (Key.fromText name) o
field _ _ = Nothing

spec :: Spec
spec = describe "LangGraph.Stream.Types" $ do
  it "builds one part per mode with its mode, namespace and payload" $ do
    let ns = Namespace ["sub", "graph"]
        pause = Interrupt (Aeson.String "pause") Nothing Nothing
        v = Aeson.object ["k" Aeson..= (1 :: Int)]
        cases =
          [ (StreamValues, PayloadValues v [pause])
          , (StreamUpdates, PayloadUpdates (Map.fromList [("node_a", v)]))
          , (StreamMessages, PayloadMessages (MessageDelta v) v)
          , (StreamMessages, PayloadMessages (MessageWhole v) v)
          , (StreamCustom, PayloadCustom v)
          , (StreamCheckpoints, PayloadCheckpoints v)
          , (StreamTasks, PayloadTasks v)
          , (StreamDebug, PayloadDebug v)
          , (StreamTools, PayloadTools v)
          ]
    mapM_
      ( \(mode, payload) -> do
          let part = StreamPart ns payload
          partMode part `shouldBe` mode
          partNamespace part `shouldBe` ns
          partPayload part `shouldBe` payload
      )
      cases
    map fst cases `shouldBe` [StreamValues, StreamUpdates, StreamMessages, StreamMessages, StreamCustom, StreamCheckpoints, StreamTasks, StreamDebug, StreamTools]

  it "reads every field of the task payloads" $ do
    let v = Aeson.String "in"
        pause = Interrupt (Aeson.String "pause") Nothing Nothing
        started = TaskStarted {taskId = "t1", taskName = "node_a", taskInput = v, taskTriggers = ["start"]}
        finished =
          TaskFinished
            { taskId = "t1"
            , taskName = "node_a"
            , taskError = Just "bad"
            , taskInterrupts = [pause]
            , taskResult = Map.fromList [("value", v)]
            }
    (taskId started, taskName started, taskInput started, taskTriggers started)
      `shouldBe` ("t1", "node_a", v, ["start"])
    ( taskId finished
      , taskName finished
      , taskError finished
      , taskInterrupts finished
      , taskResult finished
      )
      `shouldBe` ("t1", "node_a", Just "bad", [pause], Map.fromList [("value", v)])

  it "reads every field of the debug payloads" $ do
    let v = Aeson.String "snap"
        started = TaskStarted "t1" "n" v []
        finished = TaskFinished "t1" "n" Nothing [] Map.empty
        cp = DebugCheckpoint {debugStep = 1, debugTimestamp = 10, debugCheckpointValue = v}
        tk = DebugTask {debugStep = 2, debugTimestamp = 20, debugTaskPayload = started}
        rs = DebugTaskResult {debugStep = 3, debugTimestamp = 30, debugResultPayload = finished}
    (debugStep cp, debugTimestamp cp, debugCheckpointValue cp) `shouldBe` (1, 10, v)
    (debugStep tk, debugTimestamp tk, debugTaskPayload tk) `shouldBe` (2, 20, started)
    (debugStep rs, debugTimestamp rs, debugResultPayload rs) `shouldBe` (3, 30, finished)

  it "a part becomes an event with a namespace list" $ do
    let v = Aeson.object ["key" Aeson..= ("val" :: Text)]
        part = StreamPart (Namespace ["sub", "graph"]) (PayloadValues v [])
    ev <- convertToProtocolEvent part
    eventMethod ev `shouldBe` EventMethod "values"
    eventNamespace ev `shouldBe` ["sub", "graph"]
    eventTimestamp ev `shouldSatisfy` (> 0)
    eventData ev `shouldBe` EventPart (PayloadValues v [])
    let json = Just (protocolEventJSON ev)
        params = json >>= field "params"
    (json >>= field "type") `shouldBe` Just (Aeson.String "event")
    (json >>= field "method") `shouldBe` Just (Aeson.String "values")
    (params >>= field "namespace") `shouldBe` Just (Aeson.toJSON ["sub", "graph" :: Text])
    (params >>= field "data") `shouldBe` Just v
    (params >>= field "timestamp") `shouldBe` Just (Aeson.toJSON (eventTimestamp ev))

  describe "the method of an event is the mode name" $ do
    let v = Aeson.object ["k" Aeson..= (1 :: Int)]
        method name payload =
          it ("a " <> name <> " part converts to an event with the method " <> name) $ do
            ev <- convertToProtocolEvent (StreamPart (Namespace []) payload)
            eventMethod ev `shouldBe` EventMethod (fromString name)
            (Just (protocolEventJSON ev) >>= field "method")
              `shouldBe` Just (Aeson.String (fromString name))
    method "values" (PayloadValues v [])
    method "updates" (PayloadUpdates (Map.fromList [("node_a", v)]))
    method "messages" (PayloadMessages (MessageDelta v) v)
    method "custom" (PayloadCustom v)
    method "checkpoints" (PayloadCheckpoints v)
    method "tasks" (PayloadTasks v)
    method "debug" (PayloadDebug v)
    method "tools" (PayloadTools v)

  it "uses the StreamMode of LangGraph.Types for every mode name" $
    map streamModeName [StreamValues, StreamUpdates, StreamMessages, StreamCustom, StreamCheckpoints, StreamTasks, StreamDebug, StreamTools]
      `shouldBe` ["values", "updates", "messages", "custom", "checkpoints", "tasks", "debug", "tools"]

  it "interrupts survive the conversion" $ do
    let pause = Interrupt (Aeson.String "pause") Nothing Nothing
        v = Aeson.Null
    withInt <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadValues v [pause]))
    other <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadCustom v))
    eventInterrupts withInt `shouldBe` [pause]
    eventInterrupts other `shouldBe` []
    (Just (protocolEventJSON withInt) >>= field "params" >>= field "interrupts")
      `shouldBe` Just (Aeson.toJSON [Aeson.object ["value" Aeson..= ("pause" :: Text)]])
    (Just (protocolEventJSON other) >>= field "params" >>= field "interrupts") `shouldBe` Nothing

  it "reads every field of the tool-call events" $ do
    let v = Aeson.String "x"
        s = ToolStarted {toolCallId = "tc1", toolName = "echo", toolInput = Just v}
        d = ToolOutputDelta {toolCallId = "tc1", toolDelta = v}
        f = ToolFinished {toolCallId = "tc1", toolOutput = v}
        e = ToolError {toolCallId = "tc1", toolErrorMessage = "nope"}
    (toolCallId s, toolName s, toolInput s) `shouldBe` ("tc1", "echo", Just v)
    (toolCallId d, toolDelta d) `shouldBe` ("tc1", v)
    (toolCallId f, toolOutput f) `shouldBe` ("tc1", v)
    (toolCallId e, toolErrorMessage e) `shouldBe` ("tc1", "nope")
