module LangChain.Core.Messages.ChatSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Chat chunks with different roles cannot be added


import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Load (corePolicy, dumpd, loadAs)
import LangChain.Core.Messages.Base (BaseMessage (..), Content (..))
import LangChain.Core.Messages.Base (MessageError (..))
import LangChain.Core.Messages.Chat
  ( ChatMessage (..)
  , ChatMessageChunk (..)
  , chatMessageChunkFromJson
  , chatMessageChunkToJson
  , chatMessageChunkType
  , chatMessageFromJson
  , chatMessageRole
  , chatMessageToJson
  , chatMessageType
  )
import LangChain.Core.Messages.Types (MessageChunk (..), addMessageChunk)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "LangChain.Core.Messages.Chat" $ do
  describe "type names" $ do
    it "reports chat" $ do
      chatMessageType `shouldBe` "chat"

    it "reports ChatMessageChunk" $ do
      chatMessageChunkType `shouldBe` "ChatMessageChunk"

  describe "role" $ do
    it "keeps the role judge" $ do
      chatMessageRole (ChatMessage (baseMessage "Verdict" Nothing Nothing) "judge")
        `shouldBe` "judge"

    it "requires a role when reading" $ do
      let value =
            object
              [ "type" .= ("chat" :: Text)
              , "data"
                  .= object
                    [ "content" .= ("Verdict" :: Text)
                    , "additional_kwargs" .= object []
                    , "response_metadata" .= object []
                    , "type" .= ("chat" :: Text)
                    , "name" .= (Nothing :: Maybe Text)
                    , "id" .= (Nothing :: Maybe Text)
                    ]
              ]
      chatMessageFromJson value `shouldSatisfy` isLeft

  describe "JSON" $ do
    it "writes and reads back a chat message" $ do
      let message =
            ChatMessage
              (baseMessage "Verdict" (Just "alice") (Just "c1"))
              "judge"
          dataObject =
            object
              [ "content" .= ("Verdict" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("chat" :: Text)
              , "name" .= ("alice" :: Text)
              , "id" .= ("c1" :: Text)
              , "role" .= ("judge" :: Text)
              ]
          expected =
            object
              [ "type" .= ("chat" :: Text)
              , "data" .= dataObject
              ]
      chatMessageToJson message `shouldBe` expected
      chatMessageFromJson expected `shouldBe` Right message

    it "writes and reads back a chat chunk" $ do
      let message =
            ChatMessageChunk
              (ChatMessage (baseMessage "Verdict" Nothing Nothing) "judge")
          dataObject =
            object
              [ "content" .= ("Verdict" :: Text)
              , "additional_kwargs" .= object []
              , "response_metadata" .= object []
              , "type" .= ("ChatMessageChunk" :: Text)
              , "name" .= (Nothing :: Maybe Text)
              , "id" .= (Nothing :: Maybe Text)
              , "role" .= ("judge" :: Text)
              ]
          expected =
            object
              [ "type" .= ("ChatMessageChunk" :: Text)
              , "data" .= dataObject
              ]
      chatMessageChunkToJson message `shouldBe` expected
      chatMessageChunkFromJson expected `shouldBe` Right message

  describe "serialization" $ do
    it "writes and reads back a chat message and chunk with dumpd and load" $ do
      let message = ChatMessage (baseMessage "Verdict" (Just "alice") (Just "c1")) "judge"
          chunk = ChatMessageChunk message
      loadAs corePolicy (dumpd message) `shouldBe` Right message
      loadAs corePolicy (dumpd chunk) `shouldBe` Right chunk

  describe "chunk addition" $ do
    it "refuses judge plus user with ChatRoleMismatch" $ do
      let first =
            ChatChunk
              (ChatMessageChunk (ChatMessage (baseMessage "I am" Nothing Nothing) "judge"))
          other =
            ChatChunk
              (ChatMessageChunk (ChatMessage (baseMessage " indeed." Nothing Nothing) "user"))
      addMessageChunk first [other]
        `shouldBe` Left
          (MessageError "Cannot concatenate ChatMessageChunks with different roles.")

    it "merges two chat chunks with the same role" $ do
      let first =
            ChatChunk
              (ChatMessageChunk (ChatMessage (baseMessage "I am" Nothing Nothing) "judge"))
          other =
            ChatChunk
              (ChatMessageChunk (ChatMessage (baseMessage " indeed." Nothing Nothing) "judge"))
          expected =
            ChatChunk
              ( ChatMessageChunk
                  (ChatMessage (baseMessage "I am indeed." Nothing Nothing) "judge")
              )
      addMessageChunk first [other] `shouldBe` Right expected

-- | Build a chat message with the common fields the tests use.
baseMessage :: Text -> Maybe Text -> Maybe Text -> BaseMessage
baseMessage content name identifier =
  BaseMessage
    { messageContent = TextContent content
    , messageAdditionalKwargs = Map.empty
    , messageResponseMetadata = Map.empty
    , messageName = name
    , messageId = identifier
    }
