module LangGraph.Stream.LifecycleSpec (spec) where

import LangGraph.Stream.Lifecycle
  ( LifecyclePayload (..)
  , SubgraphStatus (..)
  , newTasksState
  , noteTaskNamespace
  , parseNsSegment
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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
