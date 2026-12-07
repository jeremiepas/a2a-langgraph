module LangChain.Core.Messages.FunctionSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..))
import LangChain.Core.Messages.Function
  ( FunctionMessage (..)
  , FunctionMessageChunk (..)
  , functionMessageChunkFromJson
  , functionMessageChunkToJson
  , functionMessageChunkType
  , functionMessageFromJson
  , functionMessageName
  , functionMessageToJson
  , functionMessageType
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "LangChain.Core.Messages.Function" $ do
  describe "type names" $ do
    it "reports function" $ do
      functionMessageType `shouldBe` "function"

    it "reports FunctionMessageChunk" $ do
      functionMessageChunkType `shouldBe` "FunctionMessageChunk"

  describe "name" $ do
    it "keeps the name lookup" $ do
      functionMessageName
        (FunctionMessage (baseMessage "42" Nothing Nothing) "lookup")
        `shouldBe` "lookup"

    it "requires a name when reading" $ do
      let value =
            object
              [ "type" .= ("function" :: Text)
              , "data"
                  .= object
                    [ "content" .= ("42" :: Text)
                    , "additional_kwargs" .= object []
                    , "response_metadata" .= object []
                    , "type" .= ("function" :: Text)
                    , "name" .= (Nothing :: Maybe Text)
                    , "id" .= (Nothing :: Maybe Text)
                    ]
              ]
      functionMessageFromJson value `shouldSatisfy` isLeft

  describe "JSON" $ do
    it "writes and reads back a function message" $ do
      let message =
            FunctionMessage
              (baseMessage "42" (Just "lookup") (Just "f1"))
              "lookup"
          dataObject =
            object
              [ "content" .= ("42" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("function" :: Text)
              , "name" .= ("lookup" :: Text)
              , "id" .= ("f1" :: Text)
              ]
          expected =
            object
              [ "type" .= ("function" :: Text)
              , "data" .= dataObject
              ]
      functionMessageToJson message `shouldBe` expected
      functionMessageFromJson expected `shouldBe` Right message

    it "writes and reads back a function chunk" $ do
      let message =
            FunctionMessageChunk
              (FunctionMessage (baseMessage "42" (Just "lookup") Nothing) "lookup")
          dataObject =
            object
              [ "content" .= ("42" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("FunctionMessageChunk" :: Text)
              , "name" .= ("lookup" :: Text)
              , "id" .= (Nothing :: Maybe Text)
              ]
          expected =
            object
              [ "type" .= ("FunctionMessageChunk" :: Text)
              , "data" .= dataObject
              ]
      functionMessageChunkToJson message `shouldBe` expected
      functionMessageChunkFromJson expected `shouldBe` Right message

-- | Build a function message with the common fields the tests use.
baseMessage :: Text -> Maybe Text -> Maybe Text -> BaseMessage
baseMessage content name identifier =
  BaseMessage
    { messageContent = TextContent content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = name
    , messageId = identifier
    }
