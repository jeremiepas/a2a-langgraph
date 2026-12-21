module LangGraph.Stream.LifecycleSpec (spec) where

import Control.Exception (ErrorCall (..), toException)
import qualified Data.Aeson as Aeson
import Data.Aeson (Value, object, (.=))
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Errors (LangGraphError (..))
import LangGraph.Stream.Channel (channelDrain, channelSubscribe)
import LangGraph.Stream.Lifecycle
  ( LifecycleCause (..)
  , LifecyclePayload (..)
  , SubgraphStatus (..)
  , lifecycleTransformer
  , newTasksState
  , noteTaskNamespace
  , parseNsSegment
  )
import LangGraph.Stream.Mux
  ( StreamMux
  , muxClose
  , muxFail
  , muxLog
  , muxProjections
  , muxPush
  , newStreamMux
  , projectionChannel
  )
import LangGraph.Stream.Types
  ( Namespace (..)
  , PartPayload (..)
  , ProtocolEvent
  , StreamPart (..)
  , convertToProtocolEvent
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A root multiplexer with the lifecycle transformer and a pull on its
-- projection and on its main log.
setup :: IO (StreamMux, IO [LifecyclePayload], IO [ProtocolEvent])
setup = do
  mux <- newStreamMux (Namespace []) [lifecycleTransformer]
  ch <- case Map.lookup "lifecycle" (muxProjections mux) >>= projectionChannel of
    Just c -> pure c
    Nothing -> fail "no lifecycle projection"
  _ <- channelSubscribe ch
  _ <- channelSubscribe (muxLog mux)
  pure (mux, channelDrain ch, channelDrain (muxLog mux))

taskEvent :: [Text] -> Value -> IO ProtocolEvent
taskEvent ns v = convertToProtocolEvent (StreamPart (Namespace ns) (PayloadTasks v))

started :: Text -> Value
started tid = object ["id" .= tid, "name" .= ("tool" :: Text), "input" .= Aeson.Null, "triggers" .= ([] :: [Text])]

finished :: Text -> Value -> [Value] -> Value
finished tid err ints =
  object ["id" .= tid, "name" .= ("agent" :: Text), "error" .= err, "interrupts" .= ints, "result" .= object []]

pushTask :: StreamMux -> [Text] -> Value -> IO ()
pushTask mux ns v = taskEvent ns v >>= fmap (const ()) . muxPush mux

events :: [LifecyclePayload] -> [SubgraphStatus]
events = map lifecycleEvent

spec :: Spec
spec = describe "LangGraph.Stream.Lifecycle" $ do
  it "parses a namespace segment" $ do
    parseNsSegment "agent:abc123" `shouldBe` ("agent", Just "abc123")
    parseNsSegment "agent" `shouldBe` ("agent", Nothing)

  it "started names the graph and the call" $ do
    st <- newTasksState
    p <- noteTaskNamespace st Nothing ["agent:abc123"]
    p
      `shouldBe` Just
        LifecyclePayload
          { lifecycleEvent = SubgraphStarted
          , lifecycleNamespace = ["agent:abc123"]
          , lifecycleGraphName = Just "agent"
          , lifecycleTriggerCallId = Just "abc123"
          , lifecycleCause = Nothing
          , lifecycleError = Nothing
          }

  it "a repeated namespace starts once" $ do
    st <- newTasksState
    _ <- noteTaskNamespace st Nothing ["agent:abc"]
    again <- noteTaskNamespace st Nothing ["agent:abc"]
    again `shouldBe` Nothing

  it "a namespace without a task identifier starts silently" $ do
    st <- newTasksState
    p <- noteTaskNamespace st Nothing ["agent"]
    p `shouldBe` Nothing

  describe "lifecycleTransformer" $ do
    it "the started cause is the tool call when the namespace names a subagent" $ do
      (mux, pulls, _) <- setup
      pushTask
        mux
        ["agent:abc"]
        ( object
            [ "id" .= ("t1" :: Text)
            , "name" .= ("tool" :: Text)
            , "input" .= object ["tool_call" .= object ["id" .= ("call-1" :: Text)]]
            , "metadata" .= object ["lc_agent_name" .= ("researcher" :: Text)]
            ]
        )
      ps <- pulls
      map lifecycleGraphName ps `shouldBe` [Just "researcher"]
      map lifecycleCause ps `shouldBe` [Just (CauseToolCall "call-1")]

    it "without an agent name the parsed node name is used and there is no cause" $ do
      (mux, pulls, _) <- setup
      pushTask
        mux
        ["worker:abc"]
        ( object
            [ "id" .= ("t1" :: Text)
            , "name" .= ("tool" :: Text)
            , "input" .= object ["tool_call" .= object ["id" .= ("call-1" :: Text)]]
            ]
        )
      ps <- pulls
      map lifecycleGraphName ps `shouldBe` [Just "worker"]
      map lifecycleCause ps `shouldBe` [Nothing]

    it "starts a grandchild namespace at every depth" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      pushTask mux ["agent:abc", "tool:def"] (started "t2")
      ps <- pulls
      map lifecycleNamespace ps `shouldBe` [["agent:abc"], ["agent:abc", "tool:def"]]
      map lifecycleGraphName ps `shouldBe` [Just "agent", Just "tool"]
      events ps `shouldBe` [SubgraphStarted, SubgraphStarted]

    it "completes on the parent result" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      pushTask mux [] (finished "abc" Aeson.Null [])
      ps <- pulls
      events ps `shouldBe` [SubgraphStarted, SubgraphCompleted]
      lifecycleError (ps !! 1) `shouldBe` Nothing

    it "fails with the error text of the parent result" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      pushTask mux [] (finished "abc" (Aeson.String "bad") [])
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphFailed], Just "bad")

    it "interrupts win over an error" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      pushTask mux [] (finished "abc" (Aeson.String "should-be-suppressed") [object ["value" .= ("pause" :: Text)]])
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphInterrupted], Nothing)

    it "emits one terminal payload per namespace and completes the open ones on close" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      pushTask mux [] (finished "abc" Aeson.Null [])
      pushTask mux [] (finished "abc" Aeson.Null [])
      pushTask mux ["other:xyz"] (started "t2")
      muxClose mux
      events <$> pulls >>= (`shouldBe` [SubgraphStarted, SubgraphCompleted, SubgraphStarted, SubgraphCompleted])

    it "closing adds no terminal payload for a namespace without an identifier" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent"] (started "t1")
      muxClose mux
      pulls >>= (`shouldBe` [])

    it "a drain ends as drained, without an error text" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      muxFail mux (toException (GraphDrained "sigterm"))
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphDrained], Nothing)

    it "a failed run ends open namespaces as failed with the error text" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      muxFail mux (toException (ErrorCall "boom"))
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphFailed], Just "boom")

    it "removes the tasks events from the main log" $ do
      (mux, _, logged) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      length <$> logged >>= (`shouldBe` 0)
