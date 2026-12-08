module LangChain.Core.Messages.HumanSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Every message type reports its name


import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..), MessageError (..))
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
import LangChain.Core.Messages.System
  ( SystemMessage (..)
  , SystemMessageChunk (..)
  )
import LangChain.Core.Messages.Types (MessageChunk (..), addMessageChunk)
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

  describe "serialization" $ do
    it "writes and reads back a human message and chunk with dumpd and load" $ do
      let message = HumanMessage (baseMessage "Hi" (Just "bob") (Just "m1"))
          chunk = HumanMessageChunk message
      loadAs corePolicy (dumpd message) `shouldBe` Right message
      loadAs corePolicy (dumpd chunk) `shouldBe` Right chunk

  describe "chunk addition" $ do
    it "adds a list of human chunks into one" $ do
      let first = HumanChunk (HumanMessageChunk (HumanMessage (baseMessage "Hello" Nothing Nothing)))
          others =
            [ HumanChunk (HumanMessageChunk (HumanMessage (baseMessage " " Nothing Nothing)))
            , HumanChunk (HumanMessageChunk (HumanMessage (baseMessage "World" Nothing Nothing)))
            ]
          expected =
            HumanChunk
              (HumanMessageChunk (HumanMessage (baseMessage "Hello World" Nothing Nothing)))
      addMessageChunk first others `shouldBe` Right expected

    it "refuses a chunk of another type with a type error" $ do
      let human =
            HumanChunk
              (HumanMessageChunk (HumanMessage (baseMessage "Hi" Nothing Nothing)))
          system =
            SystemChunk
              (SystemMessageChunk (SystemMessage (baseMessage "Rules" Nothing Nothing)))
      addMessageChunk human [system]
        `shouldBe` Left
          ( MessageError
              "Cannot add message chunks of different types: \
              \HumanMessageChunk and SystemMessageChunk"
          )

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
