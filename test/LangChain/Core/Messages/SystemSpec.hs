module LangChain.Core.Messages.SystemSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..))
import LangChain.Core.Messages.System
  ( SystemMessage (..)
  , SystemMessageChunk (..)
  , systemMessageChunkFromJson
  , systemMessageChunkToJson
  , systemMessageChunkType
  , systemMessageFromJson
  , systemMessageToJson
  , systemMessageType
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.System" $ do
  describe "type names" $ do
    it "reports system" $ do
      systemMessageType `shouldBe` "system"

    it "reports SystemMessageChunk" $ do
      systemMessageChunkType `shouldBe` "SystemMessageChunk"

  describe "JSON" $ do
    it "writes and reads back a system message" $ do
      let message = SystemMessage (baseMessage "Rules" (Just "setup") (Just "s1"))
          dataObject =
            object
              [ "content" .= ("Rules" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("system" :: Text)
              , "name" .= ("setup" :: Text)
              , "id" .= ("s1" :: Text)
              ]
          expected =
            object
              [ "type" .= ("system" :: Text)
              , "data" .= dataObject
              ]
      systemMessageToJson message `shouldBe` expected
      systemMessageFromJson expected `shouldBe` Right message

    it "writes and reads back a system chunk" $ do
      let message = SystemMessageChunk (SystemMessage (baseMessage "Rules" Nothing Nothing))
          dataObject =
            object
              [ "content" .= ("Rules" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("SystemMessageChunk" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              ]
          expected =
            object
              [ "type" .= ("SystemMessageChunk" :: Text)
              , "data" .= dataObject
              ]
      systemMessageChunkToJson message `shouldBe` expected
      systemMessageChunkFromJson expected `shouldBe` Right message

-- | Build a system message with the common fields the tests use.
baseMessage :: Text -> Maybe Text -> Maybe Text -> BaseMessage
baseMessage content name identifier =
  BaseMessage
    { messageContent = TextContent content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = name
    , messageId = identifier
    }
