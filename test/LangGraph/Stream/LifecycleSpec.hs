module LangGraph.Stream.LifecycleSpec (spec) where

import Control.Exception (ErrorCall (..), toException)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Aeson as Aeson
import Data.Aeson (Value, object, (.=))
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import LangGraph.Errors (GraphError (GraphInterrupt), LangGraphError (..))
import LangGraph.Stream.Channel (channelDrain, channelSubscribe)
import LangGraph.Stream.Lifecycle
  ( LifecycleCause (..)
  , LifecyclePayload (..)
  , SubgraphRunStream
  , SubgraphStatus (..)
  , TasksState (..)
  , lifecycleTransformer
  , newTasksState
  , noteTaskNamespace
  , parseNsSegment
  , statusFromException
  , subgraphError
  , subgraphExtensions
  , subgraphGraphName
  , subgraphPath
  , subgraphStatus
  , subgraphTransformer
  , subgraphTriggerCallId
  )
import LangGraph.Stream.Mux
  ( Projection
  , StreamError (..)
  , StreamMux
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  , muxClose
  , muxFail
  , muxLog
  , muxMakeChild
  , muxProjections
  , muxPush
  , muxTransformers
  , newStreamMux
  , newStreamMuxFromTransformers
  , projectionChannel
  )
import LangGraph.Stream.Transformers
  ( tasksTransformer
  )
import LangGraph.Stream.Types
  ( EventMethod (..)
  , eventMethodName
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  , convertToProtocolEvent
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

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

-- | A root multiplexer with a single @factory@ on its main log and a pull on it.
-- Used to prove the log retention contract on its own: a @tasks@ event stays
-- when every transformer keeps it and is removed when one drops it.
setupLog :: TransformerFactory StreamMux -> IO (StreamMux, IO [ProtocolEvent])
setupLog factory = do
  mux <- newStreamMux (Namespace []) [factory]
  _ <- channelSubscribe (muxLog mux)
  pure (mux, channelDrain (muxLog mux))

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

-- | A root multiplexer with the subgraph transformer, bound to it, and a pull on
-- its @subgraphs@ projection.
setupSub :: IO (StreamMux, IO [SubgraphRunStream])
setupSub = do
  mux <- newStreamMux (Namespace []) [subgraphTransformer]
  mapM_ (`stBind` mux) (muxTransformers mux)
  (,) mux <$> subgraphsPull (muxProjections mux)

-- | A root multiplexer with the lifecycle and the subgraph transformers, bound
-- to it, and pulls on both projections: statuses and handles of the same input.
setupBoth :: IO (StreamMux, IO [LifecyclePayload], IO [SubgraphRunStream])
setupBoth = do
  mux <- newStreamMux (Namespace []) [lifecycleTransformer, subgraphTransformer]
  mapM_ (`stBind` mux) (muxTransformers mux)
  ch <- case Map.lookup "lifecycle" (muxProjections mux) >>= projectionChannel of
    Just c -> pure c
    Nothing -> fail "no lifecycle projection"
  handles <- subgraphsPull (muxProjections mux)
  _ <- channelSubscribe ch
  pure (mux, channelDrain ch, handles)

-- | Subscribe to the @subgraphs@ projection of a map of projections.
subgraphsPull :: Map.Map Text Projection -> IO (IO [SubgraphRunStream])
subgraphsPull projections = case Map.lookup "subgraphs" projections >>= projectionChannel of
  Just c -> channelSubscribe c >> pure (channelDrain c)
  Nothing -> fail "no subgraphs projection"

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
    seen <- readIORef (tsSeen st)
    open <- readIORef (tsOpen st)
    Set.member ["agent"] seen `shouldBe` True
    Map.member ["agent"] open `shouldBe` False

  describe "statusFromException" $ do
    it "maps a bare interrupt to interrupted without an error text" $ do
      statusFromException (toException (GraphInterrupt [])) `shouldBe` (SubgraphInterrupted, Nothing)
    it "maps a wrapped interrupt to interrupted without an error text" $ do
      statusFromException (toException (GraphError (GraphInterrupt []))) `shouldBe` (SubgraphInterrupted, Nothing)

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

    it "a bare interrupt ends open namespaces as interrupted without an error text" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      muxFail mux (toException (GraphInterrupt []))
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphInterrupted], Nothing)

    it "a wrapped interrupt ends open namespaces as interrupted without an error text" $ do
      (mux, pulls, _) <- setup
      pushTask mux ["agent:abc"] (started "t1")
      muxFail mux (toException (GraphError (GraphInterrupt [])))
      ps <- pulls
      (events ps, lifecycleError (ps !! 1)) `shouldBe` ([SubgraphStarted, SubgraphInterrupted], Nothing)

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

  describe "subgraphTransformer" $ do
    it "a handle appears with its path and status" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      hs <- pulls
      map subgraphPath hs `shouldBe` [["agent:abc"]]
      map subgraphGraphName hs `shouldBe` [Just "agent"]
      map subgraphTriggerCallId hs `shouldBe` [Just "abc"]
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphStarted])

    it "a grandchild lives on the child handle" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      hs <- pulls
      h <- case hs of
        [x] -> pure x
        _ -> fail "expected one handle"
      childPull <- subgraphsPull (subgraphExtensions h)
      pushTask mux ["agent:abc", "tool:def"] (started "def")
      parents <- pulls
      length parents `shouldBe` 0
      grand <- childPull
      map subgraphPath grand `shouldBe` [["agent:abc", "tool:def"]]

    it "the parent result completes the handle" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      pushTask mux [] (finished "abc" Aeson.Null [])
      hs <- pulls
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphCompleted])
      mapM subgraphError hs >>= (`shouldBe` [Nothing])

    it "finalizing completes open handles" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      muxClose mux
      hs <- pulls
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphCompleted])

    it "a failed run sets the status of the open handles" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      muxFail mux (toException (ErrorCall "boom"))
      hs <- pulls
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphFailed])
      mapM subgraphError hs >>= (`shouldBe` [Just "boom"])

    it "a bare interrupt sets the status of the open handles" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      muxFail mux (toException (GraphInterrupt []))
      hs <- pulls
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphInterrupted])
      mapM subgraphError hs >>= (`shouldBe` [Nothing])

    it "a drained run sets the status of the open handles" $ do
      (mux, pulls) <- setupSub
      pushTask mux ["agent:abc"] (started "abc")
      muxFail mux (toException (GraphDrained "sigterm"))
      hs <- pulls
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphDrained])
      mapM subgraphError hs >>= (`shouldBe` [Nothing])

  describe "the lifecycle payloads agree with the subgraph handles" $ do
    it "a started and completed run produces both terminal events and a completed handle" $ do
      (mux, pulls, handles) <- setupBoth
      pushTask mux ["agent:abc"] (started "abc")
      pushTask mux [] (finished "abc" Aeson.Null [])
      ps <- pulls
      hs <- handles
      events ps `shouldBe` [SubgraphStarted, SubgraphCompleted]
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphCompleted])
      mapM subgraphError hs >>= (`shouldBe` [Nothing])

    it "a bare interrupt produces interrupted events and interrupted handles without an error" $ do
      (mux, pulls, handles) <- setupBoth
      pushTask mux ["agent:abc"] (started "abc")
      muxFail mux (toException (GraphInterrupt []))
      ps <- pulls
      hs <- handles
      events ps `shouldBe` [SubgraphStarted, SubgraphInterrupted]
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphInterrupted])
      mapM subgraphError hs >>= (`shouldBe` [Nothing])

    it "finalizing closes every open namespace and handle as completed" $ do
      (mux, pulls, handles) <- setupBoth
      pushTask mux ["agent:abc"] (started "abc")
      muxClose mux
      ps <- pulls
      hs <- handles
      events ps `shouldBe` [SubgraphStarted, SubgraphCompleted]
      mapM subgraphStatus hs >>= (`shouldBe` [SubgraphCompleted])

    it "the child gets fresh transformer instances from the factories" $ do
      built <- newIORef (0 :: Int)
      let counter _ = modifyIORef' built (+ 1) >> pure (baseTransformer "counter")
      mux <- newStreamMux (Namespace []) [subgraphTransformer, counter]
      mapM_ (`stBind` mux) (muxTransformers mux)
      pulls <- subgraphsPull (muxProjections mux)
      readIORef built >>= (`shouldBe` 1)
      pushTask mux ["agent:abc"] (started "abc")
      hs <- pulls
      readIORef built >>= (`shouldBe` 2)
      map (Map.member "subgraphs" . subgraphExtensions) hs `shouldBe` [True]

    it "a child run needs factories, and the projection emits no handle" $ do
      tr <- subgraphTransformer (Namespace [])
      mux <- newStreamMuxFromTransformers (Namespace []) [tr]
      mapM_ (`stBind` mux) (muxTransformers mux)
      pulls <- subgraphsPull (muxProjections mux)
      muxMakeChild mux (Namespace ["agent:abc"]) `shouldThrow` (== ChildMuxNeedsFactories)
      pushTask mux ["agent:abc"] (started "abc")
      map subgraphPath <$> pulls >>= (`shouldBe` [])

    it "keeps the tasks events in the main log" $ do
      (mux, logged) <- setupLog subgraphTransformer
      pushTask mux ["agent:abc"] (started "abc")
      evs <- logged
      length evs `shouldBe` 1
      eventMethodName (eventMethod (evs !! 0)) `shouldBe` "tasks"

  describe "tasksTransformer" $ do
    it "keeps the tasks events in the main log" $ do
      (mux, logged) <- setupLog tasksTransformer
      pushTask mux ["agent:abc"] (started "abc")
      evs <- logged
      length evs `shouldBe` 1
      eventMethodName (eventMethod (evs !! 0)) `shouldBe` "tasks"
