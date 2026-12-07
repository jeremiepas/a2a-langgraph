module LangChain.Core.Messages.UtilsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified LangChain.Core.Messages.Base as Base
import qualified LangChain.Core.Messages.Human as Human
import LangChain.Core.Messages.Tool (ToolCall (..), toolCallTypeName)
import LangChain.Core.Messages.Types
  ( Message (..)
  , messageAdditionalKwargs
  , messageContent
  , messageId
  , messageName
  , messageToolCalls
  , messageType
  )
import LangChain.Core.Messages.Utils
  ( MessageLike (..)
  , messagesFromJson
  , toMessages
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

spec :: Spec
spec = describe "LangChain.Core.Messages.Utils" $ do
  describe "toMessages" $ do
    it "turns the text 14.1 into a human message" $ do
      let result = toMessages [LikeText "14.1"]
      fmap (map messageType) result `shouldBe` Right ["human"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "14.1"]

    it "turns (system, 11.1) into a system message" $ do
      let result =
            toMessages [LikePair "system" (Base.TextContent "11.1")]
      fmap (map messageType) result `shouldBe` Right ["system"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "11.1"]

    it "marks a developer system message with __openai_role__ set to developer" $ do
      let input =
            object
              [ "role" .= ("developer" :: Text)
              , "content" .= ("6.1" :: Text)
              ]
          result = toMessages [LikeObject input]
      fmap (map messageType) result `shouldBe` Right ["system"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "6.1"]
      fmap (map messageAdditionalKwargs) result
        `shouldBe` Right
          [Map.fromList [("__openai_role__", String "developer")]]

    it "parses the 8.5 function call into name 8.4 and arguments {8.2:8.3}" $ do
      let input =
            object
              [ "role" .= ("assistant" :: Text)
              , "content"
                  .= [ object
                        [ "type" .= ("text" :: Text)
                        , "text" .= ("8.1" :: Text)
                        ]
                     ]
              , "tool_calls"
                  .= [ object
                        [ "type" .= ("function" :: Text)
                        , "id" .= ("8.5" :: Text)
                        , "function"
                            .= object
                              [ "name" .= ("8.4" :: Text)
                              , "arguments" .= ("{\"8.2\": \"8.3\"}" :: Text)
                              ]
                        ]
                     ]
              , "name" .= ("8.6" :: Text)
              ]
          result = toMessages [LikeObject input]
          expectedCall =
            ToolCall
              { toolCallId = Just "8.5"
              , toolCallName = "8.4"
              , toolCallArgs = object ["8.2" .= ("8.3" :: Text)]
              , toolCallType = Just toolCallTypeName
              }
      fmap (map messageType) result `shouldBe` Right ["ai"]
      fmap (map messageToolCalls) result `shouldBe` Right [[expectedCall]]
      fmap (map messageName) result `shouldBe` Right [Just "8.6"]
      fmap (map (Base.messageText . messageContent)) result
        `shouldBe` Right ["8.1"]

    it "refuses an unknown role with an error naming the accepted roles" $ do
      let input =
            object
              [ "role" .= ("wizard" :: Text)
              , "content" .= ("" :: Text)
              ]
      case toMessages [LikeObject input] of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "Unexpected message type"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "human"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "developer"
        Right messages ->
          expectationFailure
            ("expected the unknown role to fail, got " <> show (map messageType messages))

    it "reads a constructor envelope through the class-name allowlist" $ do
      let envelope =
            object
              [ "lc" .= (1 :: Int)
              , "type" .= ("constructor" :: Text)
              , "id"
                  .= ( ["langchain_core", "messages", "human", "HumanMessage"]
                         :: [Text]
                     )
              , "kwargs"
                  .= object
                    [ "content" .= ("envelope" :: Text)
                    , "id" .= ("e1" :: Text)
                    ]
              ]
          result = toMessages [LikeEnvelope envelope]
      fmap (map messageType) result `shouldBe` Right ["human"]
      fmap (map messageContent) result
        `shouldBe` Right [Base.TextContent "envelope"]
      fmap (map messageId) result `shouldBe` Right [Just "e1"]

  describe "messagesFromJson" $ do
    it "round-trips Hi with identifier 1 through messageToObject and messagesFromJson" $ do
      let base =
            Base.BaseMessage
              { Base.messageContent = Base.TextContent "Hi"
              , Base.messageAdditionalKwargs = Map.empty
              , Base.messageResponseMetadata = Map.empty
              , Base.messageName = Nothing
              , Base.messageId = Just "1"
              }
          message = MessageHuman (Human.HumanMessage base)
          dataObject = Base.messageToObject base "human"
          envelope = Base.messageToJson base "human"
      messagesFromJson [envelope] `shouldBe` Right [message]
      messagesFromJson [dataObject] `shouldBe` Right [message]

    it "refuses an unexpected type with an error naming it" $ do
      let value =
            object
              [ "type" .= ("wizard" :: Text)
              , "data" .= object []
              ]
      case messagesFromJson [value] of
        Left err -> do
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "wizard"
          Base.messageErrorText err
            `shouldSatisfy` Text.isInfixOf "unexpected message type"
        Right messages ->
          expectationFailure
            ("expected the unknown type to fail, got " <> show (map messageType messages))
