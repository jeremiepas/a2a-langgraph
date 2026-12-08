-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The unified message and chunk types over every message constructor.
--
-- Python stores every message in one discriminated union and reads it through
-- the common @BaseMessage@ fields and a handful of helpers. This module closes
-- the hierarchy in the same way: 'Message' is the sum of the seven message
-- types, 'MessageChunk' the sum of the six chunk types, 'Role' names the
-- speaker and the generic accessors read a field from any constructor.
--
-- The exported names are also the names the state-graph layer uses: 'Message',
-- 'Role', 'ToolCall', 'MessageStatus' and the @messageId@, @messageRole@,
-- @messageContent@, @messageToolCalls@, @messageToolCallId@, @messageName@ and
-- @messageStatus@ accessors. A module that re-exports them, such as
-- @LangGraph.Graph.Message@, therefore needs only an import change.
module LangChain.Core.Messages.Types
  ( Message (..)
  , MessageChunk (..)
  , Role (..)
  , ToolCall (..)
  , MessageStatus (..)
  , messageType
  , messageId
  , messageName
  , messageContent
  , messageAdditionalKwargs
  , messageResponseMetadata
  , messageText
  , messageRole
  , messageToolCalls
  , messageInvalidToolCalls
  , messageToolCallId
  , messageStatus
  , messageChunkToMessage
  , messageToChunk
  , addMessageChunk
  ) where

import Data.Aeson (Value)
import Data.Foldable (foldlM)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified LangChain.Core.Messages.AI as AI
import qualified LangChain.Core.Messages.Base as Base
import qualified LangChain.Core.Messages.Chat as Chat
import qualified LangChain.Core.Messages.Function as Function
import qualified LangChain.Core.Messages.Human as HumanModule
import LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeDicts
  , mergeObj
  )
import qualified LangChain.Core.Messages.Modifier as Modifier
import qualified LangChain.Core.Messages.System as SystemModule
import LangChain.Core.Messages.Tool (InvalidToolCall, MessageStatus (..), ToolCall (..))
import qualified LangChain.Core.Messages.Tool as ToolModule

-- | A message of any concrete type.
--
-- The constructor names are prefixed with @Message@ so that they stay distinct
-- from the four role constructors and from the concrete records they wrap.
data Message
  = MessageHuman HumanModule.HumanMessage
  -- ^ A message from the user.
  | MessageSystem SystemModule.SystemMessage
  -- ^ A message that primes the behaviour of the model.
  | MessageAI !AI.AIMessage
  -- ^ A model response, with its tool calls and usage metadata.
  | MessageTool !ToolModule.ToolMessage
  -- ^ A message that answers a tool call.
  | MessageChat !Chat.ChatMessage
  -- ^ A message with an arbitrary speaker role.
  | MessageFunction !Function.FunctionMessage
  -- ^ A message that carries the result of a function.
  | MessageRemove !Modifier.RemoveMessage
  -- ^ A message that removes another message by its identifier.
  deriving stock (Eq, Show)

-- | A streamed fragment of any concrete message type.
data MessageChunk
  = HumanChunk HumanModule.HumanMessageChunk
  -- ^ A fragment of a human message.
  | SystemChunk SystemModule.SystemMessageChunk
  -- ^ A fragment of a system message.
  | AIChunk !AI.AIMessageChunk
  -- ^ A fragment of an AI message.
  | ToolChunk ToolModule.ToolMessageChunk
  -- ^ A fragment of a tool message.
  | ChatChunk Chat.ChatMessageChunk
  -- ^ A fragment of a chat message.
  | FunctionChunk Function.FunctionMessageChunk
  -- ^ A fragment of a function message.
  deriving stock (Eq, Show)

-- | The speaker of a message.
--
-- The four constructors the state-graph layer already uses are kept, and the
-- chat and function types add their own arms. A chat message carries its role
-- as text; a function message has no configurable speaker.
data Role
  = Human
  -- ^ A human message.
  | Assistant
  -- ^ An AI message.
  | System
  -- ^ A system message.
  | Tool
  -- ^ A tool message.
  | ChatRole !Text
  -- ^ The role text of a chat message.
  | FunctionRole
  -- ^ A function message.
  deriving stock (Eq, Ord, Show)

-- | The Python type name of a message.
messageType :: Message -> Text
messageType (MessageHuman _) = HumanModule.humanMessageType
messageType (MessageSystem _) = SystemModule.systemMessageType
messageType (MessageAI _) = AI.aiMessageType
messageType (MessageTool _) = ToolModule.toolMessageType
messageType (MessageChat _) = Chat.chatMessageType
messageType (MessageFunction _) = Function.functionMessageType
messageType (MessageRemove _) = Modifier.removeMessageType

-- | Read the optional identifier of a message.
messageId :: Message -> Maybe Text
messageId = Base.messageId . messageBase

-- | Read the optional name of a message.
messageName :: Message -> Maybe Text
messageName = Base.messageName . messageBase

-- | Read the content of a message.
messageContent :: Message -> Base.Content
messageContent = Base.messageContent . messageBase

-- | Read the additional data of a message.
messageAdditionalKwargs :: Message -> Map Text Value
messageAdditionalKwargs = Base.messageAdditionalKwargs . messageBase

-- | Read the response metadata of a message.
messageResponseMetadata :: Message -> Map Text Value
messageResponseMetadata = Base.messageResponseMetadata . messageBase

-- | Read the content of a message as one text.
messageText :: Message -> Text
messageText = Base.messageText . messageContent

-- | Read the speaker of a message.
--
-- A remove message has no speaker in Python. The accessor reports its type name
-- as a 'ChatRole' so that it stays total for every constructor.
messageRole :: Message -> Role
messageRole (MessageHuman _) = Human
messageRole (MessageSystem _) = System
messageRole (MessageAI _) = Assistant
messageRole (MessageTool _) = Tool
messageRole (MessageChat message) = ChatRole (Chat.chatMessageRole message)
messageRole (MessageFunction _) = FunctionRole
messageRole (MessageRemove _) = ChatRole Modifier.removeMessageType

-- | Read the valid tool calls of a message.
--
-- Only an AI message carries tool calls; every other constructor has none.
messageToolCalls :: Message -> [ToolCall]
messageToolCalls (MessageAI message) = AI.aiToolCalls message
messageToolCalls _ = []

-- | Read the invalid tool calls of a message.
--
-- Only an AI message carries invalid tool calls; every other constructor has
-- none.
messageInvalidToolCalls :: Message -> [InvalidToolCall]
messageInvalidToolCalls (MessageAI message) = AI.aiInvalidToolCalls message
messageInvalidToolCalls _ = []

-- | Read the identifier of the call a tool message answers.
--
-- Only a tool message carries a call identifier; every other constructor has
-- none.
messageToolCallId :: Message -> Maybe Text
messageToolCallId (MessageTool message) = Just (ToolModule.toolMessageCallId message)
messageToolCallId _ = Nothing

-- | Read the status of a message.
--
-- Only a tool message reports a status; every other constructor has none.
messageStatus :: Message -> Maybe MessageStatus
messageStatus (MessageTool message) = Just (ToolModule.toolMessageStatus message)
messageStatus _ = Nothing

-- | Convert a message chunk to its parent message.
--
-- The chunk's common fields, its parsed tool calls and its extra data are kept.
-- The chunk type, the tool-call fragments and the chunk position are dropped,
-- following the Python @message_chunk_to_message@. This is the adapter a message
-- stream handle uses when it turns its accumulated chunk into the final message.
messageChunkToMessage :: MessageChunk -> Message
messageChunkToMessage (HumanChunk chunk) =
  MessageHuman (HumanModule.humanChunkMessage chunk)
messageChunkToMessage (SystemChunk chunk) =
  MessageSystem (SystemModule.systemChunkMessage chunk)
messageChunkToMessage (AIChunk chunk) =
  MessageAI (AI.aiChunkMessage chunk)
messageChunkToMessage (ToolChunk chunk) =
  MessageTool (ToolModule.toolChunkMessage chunk)
messageChunkToMessage (ChatChunk chunk) =
  MessageChat (Chat.chatChunkMessage chunk)
messageChunkToMessage (FunctionChunk chunk) =
  MessageFunction (Function.functionChunkMessage chunk)

-- | Convert a message to a chunk of its own type.
--
-- This is the inverse of 'messageChunkToMessage' for the six streamable message
-- types. The chunk's embedded message keeps every field of the message; an AI
-- chunk has no position and derives its tool-call fragments from the message's
-- parsed valid and invalid calls. A remove message has no chunk variant and
-- therefore no chunk.
messageToChunk :: Message -> Maybe MessageChunk
messageToChunk (MessageHuman message) =
  Just (HumanChunk (HumanModule.HumanMessageChunk message))
messageToChunk (MessageSystem message) =
  Just (SystemChunk (SystemModule.SystemMessageChunk message))
messageToChunk (MessageAI message) =
  Just (AIChunk (AI.newAIMessageChunk message [] Nothing))
messageToChunk (MessageTool message) =
  Just (ToolChunk (ToolModule.ToolMessageChunk message))
messageToChunk (MessageChat message) =
  Just (ChatChunk (Chat.ChatMessageChunk message))
messageToChunk (MessageFunction message) =
  Just (FunctionChunk (Function.FunctionMessageChunk message))
messageToChunk (MessageRemove _) = Nothing

-- | Read the common fields of a message.
--
-- Every concrete record wraps a 'Base.BaseMessage'. A remove message stores
-- only the identifier it removes, so the common fields are rebuilt with an
-- empty content and that identifier.
messageBase :: Message -> Base.BaseMessage
messageBase (MessageHuman message) = HumanModule.humanMessageBase message
messageBase (MessageSystem message) = SystemModule.systemMessageBase message
messageBase (MessageAI message) = AI.aiMessageBase message
messageBase (MessageTool message) = ToolModule.toolMessageBase message
messageBase (MessageChat message) = Chat.chatMessageBase message
messageBase (MessageFunction message) = Function.functionMessageBase message
messageBase (MessageRemove message) =
  Base.BaseMessage
    { Base.messageContent = Base.TextContent ""
    , Base.messageAdditionalKwargs = mempty
    , Base.messageResponseMetadata = mempty
    , Base.messageName = Nothing
    , Base.messageId = Just (Modifier.removeMessageId message)
    }

-- | Add message chunks of one type into the first chunk.
--
-- The first chunk is folded together with every later chunk from left to
-- right. Every chunk must be of the same type as the first one, so the result
-- keeps that type. The content merges with 'Base.mergeContent' and the
-- additional data and the response metadata merge with 'mergeDicts'. A chat
-- chunk refuses a different role, a function chunk a different name and a tool
-- chunk a different call identifier; a tool chunk also merges its artifact
-- with 'mergeObj' and reports an error when either side reports one. Adding a
-- chunk of another type is a 'Base.MessageError', following the Python
-- @BaseMessageChunk.__add__@ and its overrides.
addMessageChunk :: MessageChunk -> [MessageChunk] -> Either Base.MessageError MessageChunk
addMessageChunk first others = foldlM addChunkPair first others

-- | Add one later chunk into the running chunk.
addChunkPair :: MessageChunk -> MessageChunk -> Either Base.MessageError MessageChunk
addChunkPair (HumanChunk left) (HumanChunk right) =
  (HumanChunk . HumanModule.HumanMessageChunk)
    <$> mergeHumanChunk
      (HumanModule.humanChunkMessage left)
      (HumanModule.humanChunkMessage right)
addChunkPair (SystemChunk left) (SystemChunk right) =
  (SystemChunk . SystemModule.SystemMessageChunk)
    <$> mergeSystemChunk
      (SystemModule.systemChunkMessage left)
      (SystemModule.systemChunkMessage right)
addChunkPair (ChatChunk (Chat.ChatMessageChunk left)) (ChatChunk (Chat.ChatMessageChunk right)) =
  (ChatChunk . Chat.ChatMessageChunk) <$> mergeChatChunk left right
addChunkPair (FunctionChunk (Function.FunctionMessageChunk left)) (FunctionChunk (Function.FunctionMessageChunk right)) =
  (FunctionChunk . Function.FunctionMessageChunk) <$> mergeFunctionChunk left right
addChunkPair (ToolChunk (ToolModule.ToolMessageChunk left)) (ToolChunk (ToolModule.ToolMessageChunk right)) =
  (ToolChunk . ToolModule.ToolMessageChunk) <$> mergeToolChunk left right
addChunkPair (AIChunk _) (AIChunk _) =
  Left
    ( Base.MessageError
        "addMessageChunk: AI message chunks are merged by addAIMessageChunks"
    )
addChunkPair left right =
  Left
    ( Base.MessageError
        ( "Cannot add message chunks of different types: "
            <> chunkTypeName left
            <> " and "
            <> chunkTypeName right
        )
    )

-- | Merge two human chunks into the first one.
mergeHumanChunk ::
  HumanModule.HumanMessage ->
  HumanModule.HumanMessage ->
  Either Base.MessageError HumanModule.HumanMessage
mergeHumanChunk (HumanModule.HumanMessage left) (HumanModule.HumanMessage right) =
  HumanModule.HumanMessage <$> mergeChunkBase left right

-- | Merge two system chunks into the first one.
mergeSystemChunk ::
  SystemModule.SystemMessage ->
  SystemModule.SystemMessage ->
  Either Base.MessageError SystemModule.SystemMessage
mergeSystemChunk (SystemModule.SystemMessage left) (SystemModule.SystemMessage right) =
  SystemModule.SystemMessage <$> mergeChunkBase left right

-- | Merge two chat chunks into the first one, refusing two different roles.
mergeChatChunk ::
  Chat.ChatMessage ->
  Chat.ChatMessage ->
  Either Base.MessageError Chat.ChatMessage
mergeChatChunk left right
  | Chat.chatMessageRole left /= Chat.chatMessageRole right =
      Left
        ( Base.MessageError
            "Cannot concatenate ChatMessageChunks with different roles."
        )
  | otherwise = do
      base <- mergeChunkBase (Chat.chatMessageBase left) (Chat.chatMessageBase right)
      pure
        Chat.ChatMessage
          { Chat.chatMessageBase = base
          , Chat.chatMessageRole = Chat.chatMessageRole left
          }

-- | Merge two function chunks into the first one, refusing two different names.
mergeFunctionChunk ::
  Function.FunctionMessage ->
  Function.FunctionMessage ->
  Either Base.MessageError Function.FunctionMessage
mergeFunctionChunk left right
  | Function.functionMessageName left /= Function.functionMessageName right =
      Left
        ( Base.MessageError
            "Cannot concatenate FunctionMessageChunks with different names."
        )
  | otherwise = do
      base <- mergeChunkBase (Function.functionMessageBase left) (Function.functionMessageBase right)
      pure
        Function.FunctionMessage
          { Function.functionMessageBase =
              base {Base.messageName = Just (Function.functionMessageName left)}
          , Function.functionMessageName = Function.functionMessageName left
          }

-- | Merge two tool chunks into the first one.
--
-- Two different call identifiers are refused, the artifact is merged with
-- 'mergeObj', and either side reporting an error keeps the merged status an
-- error.
mergeToolChunk ::
  ToolModule.ToolMessage ->
  ToolModule.ToolMessage ->
  Either Base.MessageError ToolModule.ToolMessage
mergeToolChunk left right
  | ToolModule.toolMessageCallId left /= ToolModule.toolMessageCallId right =
      Left
        ( Base.MessageError
            "Cannot concatenate ToolMessageChunks with different tool call identifiers."
        )
  | otherwise = do
      base <- mergeChunkBase (ToolModule.toolMessageBase left) (ToolModule.toolMessageBase right)
      artifact <-
        mergeArtifact
          (ToolModule.toolMessageArtifact left)
          (ToolModule.toolMessageArtifact right)
      pure
        left
          { ToolModule.toolMessageBase = base
          , ToolModule.toolMessageArtifact = artifact
          , ToolModule.toolMessageStatus =
              max
                (ToolModule.toolMessageStatus left)
                (ToolModule.toolMessageStatus right)
          }

-- | Merge the common fields of two chunks, keeping the first identifier and
-- name.
mergeChunkBase ::
  Base.BaseMessage ->
  Base.BaseMessage ->
  Either Base.MessageError Base.BaseMessage
mergeChunkBase left right = do
  content <- Base.mergeContent (Base.messageContent left) [Base.messageContent right]
  additionalKwargs <-
    mergeChunkMap
      (Base.messageAdditionalKwargs left)
      (Base.messageAdditionalKwargs right)
  responseMetadata <-
    mergeChunkMap
      (Base.messageResponseMetadata left)
      (Base.messageResponseMetadata right)
  pure
    Base.BaseMessage
      { Base.messageContent = content
      , Base.messageAdditionalKwargs = additionalKwargs
      , Base.messageResponseMetadata = responseMetadata
      , Base.messageName = Base.messageName left
      , Base.messageId = Base.messageId left
      }

-- | Merge two provider-data maps with the dictionary rules.
mergeChunkMap ::
  Map Text Value ->
  Map Text Value ->
  Either Base.MessageError (Map Text Value)
mergeChunkMap left right =
  case mergeDicts left [right] of
    Left err -> Left (mergeChunkError err)
    Right merged -> Right merged

-- | Merge the optional artifacts of two tool chunks.
mergeArtifact ::
  Maybe Value ->
  Maybe Value ->
  Either Base.MessageError (Maybe Value)
mergeArtifact Nothing right = Right right
mergeArtifact left Nothing = Right left
mergeArtifact (Just left) (Just right) =
  Just <$> case mergeObj left right of
    Left err -> Left (mergeChunkError err)
    Right merged -> Right merged

-- | Recover a message error from a refused merge.
mergeChunkError :: MergeError -> Base.MessageError
mergeChunkError (MergeTypeError text) = Base.MessageError text
mergeChunkError (MergeValueError text) = Base.MessageError text

-- | The Python type name of a chunk constructor.
chunkTypeName :: MessageChunk -> Text
chunkTypeName (HumanChunk _) = HumanModule.humanMessageChunkType
chunkTypeName (SystemChunk _) = SystemModule.systemMessageChunkType
chunkTypeName (AIChunk _) = AI.aiMessageChunkType
chunkTypeName (ToolChunk _) = ToolModule.toolMessageChunkType
chunkTypeName (ChatChunk _) = Chat.chatMessageChunkType
chunkTypeName (FunctionChunk _) = Function.functionMessageChunkType
