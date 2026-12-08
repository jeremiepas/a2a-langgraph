module LangChain.Core.Messages.NotificationSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Marking a message copies it
-- * Marking again replaces the source and the data


import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..))
import LangChain.Core.Messages.Human
  ( HumanMessage (..)
  , humanMessageFromJson
  , humanMessageToJson
  )
import LangChain.Core.Messages.Notification
  ( NotificationMetadata (..)
  , addNotificationMetadata
  , getNotificationMetadata
  )
import LangChain.Core.Messages.Tool (MessageStatus (..), ToolMessage (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Notification" $ do
  describe "addNotificationMetadata" $ do
    it "copies done/msg_1 and adds lc_source and lc_data without mutating the original" $ do
      let original = HumanMessage (humanBase "done" (Just "msg_1") (Map.fromList [("other", Number 1)]))
          marked =
            addNotificationMetadata
              original
              "async_subagent"
              (Just (Map.fromList [("task_id", String "t_42")]))
      messageContent (humanMessageBase marked) `shouldBe` TextContent "done"
      messageId (humanMessageBase marked) `shouldBe` Just "msg_1"
      messageAdditionalKwargs (humanMessageBase marked)
        `shouldBe` Map.fromList
          [ ("other", Number 1)
          , ("lc_source", String "async_subagent")
          , ("lc_data", object ["task_id" .= ("t_42" :: Text)])
          ]
      messageAdditionalKwargs (humanMessageBase original)
        `shouldBe` Map.fromList [("other", Number 1)]

    it "keeps a tool message and its fields, and only changes its additional data" $ do
      let artifact = object ["detail" .= ("kept" :: Text)]
          original =
            ToolMessage
              { toolMessageBase = humanBase "denied" (Just "msg_1") (Map.fromList [("other", Number 1)])
              , toolMessageCallId = "call_1"
              , toolMessageArtifact = Just artifact
              , toolMessageStatus = MessageStatusError
              }
          marked =
            addNotificationMetadata
              original
              "hitl_interrupt_decision"
              (Just (Map.fromList [("decision", String "reject")]))
      toolMessageCallId marked `shouldBe` "call_1"
      toolMessageArtifact marked `shouldBe` Just artifact
      toolMessageStatus marked `shouldBe` MessageStatusError
      messageAdditionalKwargs (toolMessageBase original)
        `shouldBe` Map.fromList [("other", Number 1)]
      getNotificationMetadata marked
        `shouldBe` Just
          ( NotificationMetadata
              { notificationSource = "hitl_interrupt_decision"
              , notificationData = Just (Map.fromList [("decision", String "reject")])
              }
          )

    it "replaces first with second and drops the data" $ do
      let first =
            addNotificationMetadata
              (HumanMessage (humanBase "x" Nothing Map.empty))
              "first"
              (Just (Map.fromList [("a", Number 1)]))
          remarked = addNotificationMetadata first "second" Nothing
      getNotificationMetadata remarked
        `shouldBe` Just
          ( NotificationMetadata
              { notificationSource = "second"
              , notificationData = Nothing
              }
          )
      Map.notMember "lc_data" (messageAdditionalKwargs (humanMessageBase remarked))
        `shouldBe` True

  describe "getNotificationMetadata" $ do
    it "leaves out non-object data" $ do
      let message =
            HumanMessage
              ( humanBase
                  "x"
                  Nothing
                  ( Map.fromList
                      [ ("lc_source", String "s")
                      , ("lc_data", String "not a dict")
                      ]
                  )
              )
      getNotificationMetadata message
        `shouldBe` Just
          ( NotificationMetadata
              { notificationSource = "s"
              , notificationData = Nothing
              }
          )

    it "returns nothing for an absent or non-text source" $ do
      getNotificationMetadata (HumanMessage (humanBase "hi" Nothing Map.empty))
        `shouldBe` Nothing
      getNotificationMetadata
        ( HumanMessage
            (humanBase "x" Nothing (Map.fromList [("lc_source", Number 1)]))
        )
        `shouldBe` Nothing
      getNotificationMetadata
        ( HumanMessage
            (humanBase "x" Nothing (Map.fromList [("lc_source", Bool True)]))
        )
        `shouldBe` Nothing

    it "survives the dictionary round trip" $ do
      let marked =
            addNotificationMetadata
              (HumanMessage (humanBase "done" (Just "msg_1") Map.empty))
              "async_subagent"
              (Just (Map.fromList [("a", Number 1)]))
          restored = humanMessageFromJson (humanMessageToJson marked)
      restored `shouldBe` Right marked
      fmap getNotificationMetadata restored
        `shouldBe` Right
          ( Just
              ( NotificationMetadata
                  { notificationSource = "async_subagent"
                  , notificationData = Just (Map.fromList [("a", Number 1)])
                  }
              )
          )

-- | Build a human message with the common fields the tests use.
humanBase :: Text -> Maybe Text -> Map Text Value -> BaseMessage
humanBase content identifier additional =
  BaseMessage
    { messageContent = TextContent content
    , messageAdditionalKwargs = additional
    , messageResponseMetadata = Map.empty
    , messageName = Nothing
    , messageId = identifier
    }
