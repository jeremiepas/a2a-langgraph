module LangChain.Core.Messages.ModifierSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A remove message refuses content


import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base (Content (..), MessageError (..))
import LangChain.Core.Messages.Modifier
  ( RemoveMessage (..)
  , newRemoveMessage
  , removeMessage
  , removeMessageFromJson
  , removeMessageToJson
  , removeMessageType
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "LangChain.Core.Messages.Modifier" $ do
  describe "type names" $ do
    it "reports remove" $ do
      removeMessageType `shouldBe` "remove"

  describe "identifier" $ do
    it "keeps the identifier m2" $ do
      removeMessageId (newRemoveMessage "m2") `shouldBe` "m2"

    it "requires an identifier when reading" $ do
      let value =
            object
              [ "type" .= ("remove" :: Text)
              , "data"
                  .= object
                    [ "content" .= ("" :: Text)
                    , "additional_kwargs" .= object []
                    , "response_metadata" .= object []
                    , "type" .= ("remove" :: Text)
                    , "name" .= (Nothing :: Maybe Text)
                    ]
              ]
      removeMessageFromJson value `shouldSatisfy` isLeft

  describe "content" $ do
    it "refuses a non-empty content with RemoveMessageContentUnsupported" $ do
      removeMessage "m2" (TextContent "not allowed")
        `shouldBe` Left
          ( MessageError
              { messageErrorText =
                  "RemoveMessage does not support 'content' field."
              }
          )

    it "accepts an empty text content" $ do
      removeMessage "m2" (TextContent "")
        `shouldBe` Right (newRemoveMessage "m2")

    it "accepts an empty block content" $ do
      removeMessage "m2" (BlockContent [])
        `shouldBe` Right (newRemoveMessage "m2")

  describe "serialization" $ do
    it "writes and reads back a remove message with dumpd and load" $ do
      let message = newRemoveMessage "m2"
      loadAs corePolicy (dumpd message) `shouldBe` Right message

  describe "JSON" $ do
    it "writes an empty content and the identifier" $ do
      let dataObject =
            object
              [ "content" .= ("" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("remove" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= ("m2" :: Text)
              ]
          expected =
            object
              [ "type" .= ("remove" :: Text)
              , "data" .= dataObject
              ]
      removeMessageToJson (newRemoveMessage "m2") `shouldBe` expected

    it "writes and reads back a remove message" $ do
      let message = newRemoveMessage "m2"
      removeMessageFromJson (removeMessageToJson message)
        `shouldBe` Right message

    it "refuses a non-empty content when reading" $ do
      let value =
            object
              [ "type" .= ("remove" :: Text)
              , "data"
                  .= object
                    [ "content" .= ("not allowed" :: Text)
                    , "additional_kwargs" .= object []
                    , "response_metadata" .= object []
                    , "type" .= ("remove" :: Text)
                    , "name" .= (Nothing :: Maybe Text)
                    , "id" .= ("m2" :: Text)
                    ]
              ]
      removeMessageFromJson value `shouldSatisfy` isLeft
