module LangChain.Core.Callbacks.AgentsSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A plain action becomes one AI message
-- * A message-log action keeps its messages
-- * A non-text observation becomes JSON text
-- * An agent action declares its serialization identity

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangChain.Core.Callbacks.Agents
  ( AgentAction (..)
  , AgentActionMessageLog (..)
  , AgentFinish (..)
  , AgentStep (..)
  , actionToMessages
  , agentAction
  , agentActionMessageLog
  , agentActionMessageLogWithTool
  , agentFinish
  , agentStep
  , finishToMessages
  , observationToMessages
  )
import LangChain.Core.Load.Serializable (LCSerializable (..), lcNamespace)
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , functionMessage
  , humanMessage
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the agent records: one of each is built with its smart
-- constructor and every field is read back.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Agents" $ do
  describe "AgentAction" $ do
    it "builds an action with its tool, tool input and log" $ do
      let action =
            agentAction
              "search"
              (object ["q" .= ("x" :: String)])
              "I should search"
      actionTool action `shouldBe` "search"
      actionToolInput action
        `shouldBe` object ["q" .= ("x" :: String)]
      actionLog action `shouldBe` "I should search"

  describe "AgentActionMessageLog" $ do
    it "builds a message log holding the messages that produced the action" $ do
      let messages = [MessageAI (aiMessage (TextContent "thinking"))]
          actionLogRecord = agentActionMessageLog messages
      actionMessages actionLogRecord `shouldBe` messages

  describe "AgentStep" $ do
    it "builds a step with its action and observation" $ do
      let action = agentAction "search" (String "x") "I should search"
          step = agentStep action (object ["a" .= (1 :: Int)])
      stepAction step `shouldBe` action
      stepObservation step `shouldBe` object ["a" .= (1 :: Int)]

  describe "AgentFinish" $ do
    it "builds a finish with its return values and log" $ do
      let values = Map.fromList [("output", String "done")]
          finish = agentFinish values "finished"
      finishReturnValues finish `shouldBe` values
      finishLog finish `shouldBe` "finished"

  describe "message conversions" $ do
    it "converts a plain AgentAction to one AI message holding its log" $ do
      let action =
            agentAction
              "search"
              (object ["q" .= ("x" :: String)])
              "I should search"
      actionToMessages action
        `shouldBe` [MessageAI (aiMessage (TextContent "I should search"))]

    it "returns exactly the messages of an AgentActionMessageLog" $ do
      let messages = [MessageAI (aiMessage (TextContent "thinking"))]
          actionLogRecord = agentActionMessageLog messages
      actionToMessages actionLogRecord `shouldBe` messages

    it "renders a non-text observation as JSON in one human message" $ do
      let action =
            agentAction
              "search"
              (object ["q" .= ("x" :: String)])
              "I should search"
          step = agentStep action (object ["a" .= (1 :: Int)])
      observationToMessages (stepAction step) (stepObservation step)
        `shouldBe` [MessageHuman (humanMessage (TextContent "{\"a\": 1}"))]

    it "renders the observation of a message-log action as a function message named after the tool" $ do
      let messages = [MessageAI (aiMessage (TextContent "thinking"))]
          actionLogRecord = agentActionMessageLogWithTool "search" messages
      observationToMessages actionLogRecord (String "found")
        `shouldBe` [MessageFunction (functionMessage "search" (TextContent "found"))]

    it "converts an AgentFinish to one AI message holding its log" $ do
      let finish =
            agentFinish
              (Map.fromList [("output", String "done")])
              "finished"
      finishToMessages finish
        `shouldBe` [MessageAI (aiMessage (TextContent "finished"))]

  describe "LCSerializable" $ do
    it "declares LC serializable, type AgentAction and namespace langchain/schema/agent" $ do
      lcIsSerializable (Proxy :: Proxy AgentAction) `shouldBe` True
      lcNamespace (Proxy :: Proxy AgentAction) `shouldBe` agentNamespace
      lcId (Proxy :: Proxy AgentAction)
        `shouldBe` agentNamespace <> ["AgentAction"]

    it "declares LC serializable, type AgentFinish and namespace langchain/schema/agent" $ do
      lcIsSerializable (Proxy :: Proxy AgentFinish) `shouldBe` True
      lcNamespace (Proxy :: Proxy AgentFinish) `shouldBe` agentNamespace
      lcId (Proxy :: Proxy AgentFinish)
        `shouldBe` agentNamespace <> ["AgentFinish"]

    it "round-trips each identifier through its namespace and type" $ do
      let actionId = lcId (Proxy :: Proxy AgentAction)
          finishId = lcId (Proxy :: Proxy AgentFinish)
      init actionId <> [last actionId] `shouldBe` actionId
      init finishId <> [last finishId] `shouldBe` finishId
      (init actionId, last actionId)
        `shouldBe` (lcNamespace (Proxy :: Proxy AgentAction), "AgentAction")
      (init finishId, last finishId)
        `shouldBe` (lcNamespace (Proxy :: Proxy AgentFinish), "AgentFinish")

-- | The namespace shared by the agent records.
agentNamespace :: [Text]
agentNamespace = ["langchain", "schema", "agent"]
