module LangChain.Core.Messages.HumanSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..))
import LangChain.Core.Messages.Human
  ( HumanMessage (..)
  , HumanMessageChunk (..)
  , humanMessageChunkFromJson
  , humanMessageChunkToJson
  , humanMessageChunkType
  , humanMessageFromJson
  , humanMessageToJson
  , humanMessageType
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Human" $ do
  describe "type names" $ do
    it "reports human" $ do
      humanMessageType `shouldBe` "human"

    it "reports HumanMessageChunk" $ do
      humanMessageChunkType `shouldBe` "HumanMessageChunk"

  describe "JSON" $ do
    it "writes and reads back a human message" $ do
      let message = HumanMessage (baseMessage "Hi" (Just "bob") (Just "m1"))
          dataObject =
            object
              [ "content" .= ("Hi" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("human" :: Text)
              , "name" .= ("bob" :: Text)
              , "id" .= ("m1" :: Text)
              ]
          expected =
            object
              [ "type" .= ("human" :: Text)
              , "data" .= dataObject
              ]
      humanMessageToJson message `shouldBe` expected
      humanMessageFromJson expected `shouldBe` Right message

    it "writes and reads back a human chunk" $ do
      let message = HumanMessageChunk (HumanMessage (baseMessage "Hi" Nothing Nothing))
          dataObject =
            object
              [ "content" .= ("Hi" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("HumanMessageChunk" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              ]
          expected =
            object
              [ "type" .= ("HumanMessageChunk" :: Text)
              , "data" .= dataObject
              ]
      humanMessageChunkToJson message `shouldBe` expected
      humanMessageChunkFromJson expected `shouldBe` Right message

-- | Build a human message with the common fields the tests use.
baseMessage :: Text -> Maybe Text -> Maybe Text -> BaseMessage
baseMessage content name identifier =
  BaseMessage
    { messageContent = TextContent content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = name
    , messageId = identifier
    }
