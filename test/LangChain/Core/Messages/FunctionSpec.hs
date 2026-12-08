module LangChain.Core.Messages.FunctionSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..), MessageError (..))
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
import LangChain.Core.Messages.Types (MessageChunk (..), addMessageChunk)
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

  describe "serialization" $ do
    it "writes and reads back a function message and chunk with dumpd and load" $ do
      let message =
            FunctionMessage
              (baseMessage "42" (Just "lookup") (Just "f1"))
              "lookup"
          chunk = FunctionMessageChunk message
      loadAs corePolicy (dumpd message) `shouldBe` Right message
      loadAs corePolicy (dumpd chunk) `shouldBe` Right chunk

  describe "chunk addition" $ do
    it "refuses two different function names" $ do
      let first =
            FunctionChunk
              ( FunctionMessageChunk
                  (FunctionMessage (baseMessage "4" (Just "lookup") Nothing) "lookup")
              )
          other =
            FunctionChunk
              ( FunctionMessageChunk
                  (FunctionMessage (baseMessage "2" (Just "search") Nothing) "search")
              )
      addMessageChunk first [other]
        `shouldBe` Left
          (MessageError "Cannot concatenate FunctionMessageChunks with different names.")

    it "merges two function chunks with the same name" $ do
      let first =
            FunctionChunk
              ( FunctionMessageChunk
                  (FunctionMessage (baseMessage "4" (Just "lookup") Nothing) "lookup")
              )
          other =
            FunctionChunk
              ( FunctionMessageChunk
                  (FunctionMessage (baseMessage "2" (Just "lookup") Nothing) "lookup")
              )
          expected =
            FunctionChunk
              ( FunctionMessageChunk
                  (FunctionMessage (baseMessage "42" (Just "lookup") Nothing) "lookup")
              )
      addMessageChunk first [other] `shouldBe` Right expected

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
