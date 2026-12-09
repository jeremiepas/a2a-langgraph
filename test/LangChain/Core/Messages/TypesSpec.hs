module LangChain.Core.Messages.TypesSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import qualified LangChain.Core.Messages as Messages
import qualified LangChain.Core.Messages.AI as AI
import qualified LangChain.Core.Messages.Base as Base
import qualified LangChain.Core.Messages.Chat as Chat
import qualified LangChain.Core.Messages.Function as Function
import qualified LangChain.Core.Messages.Human as HumanModule
import qualified LangChain.Core.Messages.Modifier as Modifier
import qualified LangChain.Core.Messages.System as SystemModule
import LangChain.Core.Messages.Tool (toolCall)
import qualified LangChain.Core.Messages.Tool as ToolModule
import LangChain.Core.Messages.Types
  ( Message (..)
  , MessageChunk (..)
  , MessageStatus (..)
  , Role (..)
  , ToolCall (..)
  , messageAdditionalKwargs
  , messageContent
  , messageId
  , messageInvalidToolCalls
  , messageName
  , messageResponseMetadata
  , messageRole
  , messageStatus
  , messageText
  , messageToolCallId
  , messageToolCalls
  , messageType
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Types" $ do
  describe "messageType" $ do
    it "reports human, system, ai, tool, chat, function and remove" $ do
      map messageType allMessages
        `shouldBe` ["human", "system", "ai", "tool", "chat", "function", "remove"]

  describe "generic accessors" $ do
    it "reads id, name, content, role, tool calls, call id and status from one constructor each" $ do
      messageId humanMsg `shouldBe` Just "m1"
      messageName humanMsg `shouldBe` Just "bob"
      messageText humanMsg `shouldBe` "Hi"
      messageRole aiMsg `shouldBe` Assistant
      messageToolCalls aiMsg `shouldBe` [aiCall]
      messageToolCallId toolMsg `shouldBe` Just "call_1"
      messageStatus toolMsg `shouldBe` Just MessageStatusError

  describe "messageId" $ do
    it "reads the identifier from every constructor" $ do
      map messageId allMessages
        `shouldBe` map Just ["m1", "m2", "m3", "m4", "m5", "m6", "m7"]

  describe "messageName" $ do
    it "reads the name from every constructor" $ do
      map messageName allMessages
        `shouldBe` [ Just "bob"
                   , Just "system"
                   , Just "assistant"
                   , Just "tool"
                   , Just "judge"
                   , Just "lookup"
                   , Nothing
                   ]

  describe "messageContent" $ do
    it "reads the content from every constructor" $ do
      map messageContent allMessages
        `shouldBe` [ Base.TextContent "Hi"
                   , Base.TextContent "rules"
                   , Base.TextContent ""
                   , Base.TextContent "42"
                   , Base.TextContent "judge"
                   , Base.TextContent "lookup result"
                   , Base.TextContent ""
                   ]

  describe "messageAdditionalKwargs" $ do
    it "reads the empty additional data by default" $ do
      map messageAdditionalKwargs allMessages `shouldBe` replicate 7 Map.empty

  describe "messageResponseMetadata" $ do
    it "reads the empty response metadata by default" $ do
      map messageResponseMetadata allMessages `shouldBe` replicate 7 Map.empty

  describe "messageRole" $ do
    it "reads the role from every constructor" $ do
      map messageRole allMessages
        `shouldBe` [ Human
                   , System
                   , Assistant
                   , Tool
                   , ChatRole "judge"
                   , FunctionRole
                   , ChatRole "remove"
                   ]

  describe "messageToolCalls" $ do
    it "reads the tool calls of the AI message and none from the others" $ do
      messageToolCalls aiMsg `shouldBe` [aiCall]
      messageToolCalls humanMsg `shouldBe` []
      messageToolCalls toolMsg `shouldBe` []

  describe "messageInvalidToolCalls" $ do
    it "reads no invalid calls from a valid AI message" $ do
      messageInvalidToolCalls aiMsg `shouldBe` []

  describe "messageToolCallId" $ do
    it "reads the call identifier of the tool message and none from a human" $ do
      messageToolCallId toolMsg `shouldBe` Just "call_1"
      messageToolCallId humanMsg `shouldBe` Nothing

  describe "messageStatus" $ do
    it "reads the status of the tool message and none from a human" $ do
      messageStatus toolMsg `shouldBe` Just MessageStatusError
      messageStatus humanMsg `shouldBe` Nothing

  describe "MessageChunk" $ do
    it "holds one chunk of every constructor" $ do
      map chunkTag allChunks
        `shouldBe` ["human", "system", "ai", "tool", "chat", "function"]

  describe "state-graph names" $ do
    it "exports the same message, role, tool call and status types through the umbrella" $ do
      sameTypeSets (humanMsg, Human, aiCall, MessageStatusError)
        `shouldBe` (humanMsg, Human, aiCall, MessageStatusError)

    it "reads the same message through the union and the umbrella" $ do
      let throughUnion =
            ( messageId humanMsg
            , messageName humanMsg
            , messageContent humanMsg
            , messageRole humanMsg
            , messageToolCalls aiMsg
            , messageToolCallId toolMsg
            , messageStatus toolMsg
            )
          throughUmbrella =
            ( Messages.messageId humanMsg
            , Messages.messageName humanMsg
            , Messages.messageContent humanMsg
            , Messages.messageRole humanMsg
            , Messages.messageToolCalls aiMsg
            , Messages.messageToolCallId toolMsg
            , Messages.messageStatus toolMsg
            )
      throughUmbrella `shouldBe` throughUnion

    it "reads a tool call through the re-exported state-graph field names" $ do
      toolCallId aiCall `shouldBe` Just "call_1"
      toolCallName aiCall `shouldBe` "search"
      toolCallArgs aiCall `shouldBe` object ["q" .= ("haskell" :: Text)]
      toolCallType aiCall `shouldBe` Just "tool_call"

-- | Compile-only proof that the umbrella and the union module export the same
-- message, role, tool call and status types. A state-graph module can move
-- from one name set to the other by changing only its import.
sameTypeSets ::
  (Messages.Message, Messages.Role, Messages.ToolCall, Messages.MessageStatus) ->
  (Message, Role, ToolCall, MessageStatus)
sameTypeSets = id

-- | Every message constructor, with the fields the accessor tests read.
allMessages :: [Message]
allMessages =
  [ humanMsg
  , systemMsg
  , aiMsg
  , toolMsg
  , chatMsg
  , functionMsg
  , removeMsg
  ]

-- | The human message wrapped in the union.
humanMsg :: Message
humanMsg = MessageHuman humanMessage

-- | The system message wrapped in the union.
systemMsg :: Message
systemMsg = MessageSystem systemMessage

-- | The AI message wrapped in the union.
aiMsg :: Message
aiMsg = MessageAI aiMessage

-- | The tool message wrapped in the union.
toolMsg :: Message
toolMsg = MessageTool toolMessage

-- | The chat message wrapped in the union.
chatMsg :: Message
chatMsg = MessageChat chatMessage

-- | The function message wrapped in the union.
functionMsg :: Message
functionMsg = MessageFunction functionMessage

-- | The remove message wrapped in the union.
removeMsg :: Message
removeMsg = MessageRemove removeMessage

-- | One chunk of every chunk constructor.
allChunks :: [MessageChunk]
allChunks =
  [ HumanChunk (HumanModule.HumanMessageChunk humanMessage)
  , SystemChunk (SystemModule.SystemMessageChunk systemMessage)
  , AIChunk (AI.newAIMessageChunk aiMessage [] Nothing)
  , ToolChunk (ToolModule.ToolMessageChunk toolMessage)
  , ChatChunk (Chat.ChatMessageChunk chatMessage)
  , FunctionChunk (Function.FunctionMessageChunk functionMessage)
  ]

-- | The tag a chunk constructor reports, so every arm is covered.
chunkTag :: MessageChunk -> Text
chunkTag (HumanChunk _) = "human"
chunkTag (SystemChunk _) = "system"
chunkTag (AIChunk _) = "ai"
chunkTag (ToolChunk _) = "tool"
chunkTag (ChatChunk _) = "chat"
chunkTag (FunctionChunk _) = "function"

-- | The tool call the AI message carries.
aiCall :: ToolCall
aiCall = toolCall (Just "call_1") "search" (object ["q" .= ("haskell" :: Text)])

-- | A human message with a name and an identifier.
humanMessage :: HumanModule.HumanMessage
humanMessage =
  HumanModule.HumanMessage
    (baseMessage (Base.TextContent "Hi") (Just "bob") (Just "m1"))

-- | A system message with a name and an identifier.
systemMessage :: SystemModule.SystemMessage
systemMessage =
  SystemModule.SystemMessage
    (baseMessage (Base.TextContent "rules") (Just "system") (Just "m2"))

-- | An AI message with one tool call.
aiMessage :: AI.AIMessage
aiMessage =
  AI.newAIMessage
    (baseMessage (Base.TextContent "") (Just "assistant") (Just "m3"))
    [aiCall]
    []
    Nothing

-- | A tool message with the call identifier and an error status.
toolMessage :: ToolModule.ToolMessage
toolMessage =
  ToolModule.ToolMessage
    { ToolModule.toolMessageBase =
        baseMessage (Base.TextContent "42") (Just "tool") (Just "m4")
    , ToolModule.toolMessageCallId = "call_1"
    , ToolModule.toolMessageArtifact = Nothing
    , ToolModule.toolMessageStatus = MessageStatusError
    }

-- | A chat message with the role judge.
chatMessage :: Chat.ChatMessage
chatMessage =
  Chat.ChatMessage
    { Chat.chatMessageBase =
        baseMessage (Base.TextContent "judge") (Just "judge") (Just "m5")
    , Chat.chatMessageRole = "judge"
    }

-- | A function message named lookup.
functionMessage :: Function.FunctionMessage
functionMessage =
  Function.FunctionMessage
    { Function.functionMessageBase =
        baseMessage
          (Base.TextContent "lookup result")
          (Just "lookup")
          (Just "m6")
    , Function.functionMessageName = "lookup"
    }

-- | A remove message for the identifier m7.
removeMessage :: Modifier.RemoveMessage
removeMessage = Modifier.newRemoveMessage "m7"

-- | Build the common fields the tests use.
baseMessage :: Base.Content -> Maybe Text -> Maybe Text -> Base.BaseMessage
baseMessage content name identifier =
  Base.BaseMessage
    { Base.messageContent = content
    , Base.messageAdditionalKwargs = Map.empty
    , Base.messageResponseMetadata = Map.empty
    , Base.messageName = name
    , Base.messageId = identifier
    }
