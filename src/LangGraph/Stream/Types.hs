-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | Stream parts, the protocol event envelope and the transformer contract.
module LangGraph.Stream.Types
  ( Namespace (..)
  , StreamPart (..)
  , PartPayload (..)
  , MessageChunk (..)
  , TaskPayload (..)
  , DebugPayload (..)
  , ToolCallEvent (..)
  , partMode
  ) where

import Data.Map (Map)
import Data.Text (Text)
import LangGraph.Types (Interrupt, StreamMode (..), Value)

-- | The path of a subgraph below the root, one text segment per level. The
-- root namespace is empty.
newtype Namespace = Namespace
  { namespaceSegments :: [Text]
  -- ^ The segments of the path, outermost first.
  }
  deriving stock (Eq, Ord, Show)

-- | One message item of the @messages@ mode: either a streamed chunk of an LLM
-- call or a whole message returned by a node.
data MessageChunk
  = -- | A chunk of a streaming LLM call, as a JSON value.
    MessageDelta Value
  | -- | A finalized message, as a JSON value.
    MessageWhole Value
  deriving stock (Eq, Show)

-- | The payload of a part, one case per stream mode.
data PartPayload
  = -- | A whole-state snapshot, with the interrupts of that step.
    PayloadValues Value [Interrupt]
  | -- | A map from node name to the update that node returned.
    PayloadUpdates (Map Text Value)
  | -- | A message chunk with its metadata.
    PayloadMessages MessageChunk Value
  | -- | An arbitrary payload written through the stream writer.
    PayloadCustom Value
  | -- | A checkpoint in the format of a state snapshot.
    PayloadCheckpoints Value
  | -- | A task start or task result payload.
    PayloadTasks Value
  | -- | A debug step envelope.
    PayloadDebug Value
  | -- | A tool-call event payload.
    PayloadTools Value
  deriving stock (Eq, Show)

-- | A typed part of a run: its namespace and its payload. The mode is the one
-- of the payload, see 'partMode'.
data StreamPart = StreamPart
  { partNamespace :: Namespace
  -- ^ The subgraph path the part was produced in.
  , partPayload :: PartPayload
  -- ^ The payload of the part.
  }
  deriving stock (Eq, Show)

-- | A payload of the @tasks@ mode: the start of a task or its result.
data TaskPayload
  = -- | A task started.
    TaskStarted
      { taskId :: Text
      -- ^ The identifier of the task.
      , taskName :: Text
      -- ^ The name of the node the task runs.
      , taskInput :: Value
      -- ^ The input the task received.
      , taskTriggers :: [Text]
      -- ^ The channels that triggered the task.
      }
  | -- | A task finished.
    TaskFinished
      { taskId :: Text
      -- ^ The identifier of the task.
      , taskName :: Text
      -- ^ The name of the node the task ran.
      , taskError :: Maybe Text
      -- ^ The error text when the task failed.
      , taskInterrupts :: [Interrupt]
      -- ^ The interrupts the task raised.
      , taskResult :: Map Text Value
      -- ^ The writes the task produced, by channel name.
      }
  deriving stock (Eq, Show)

-- | A step envelope of the @debug@ mode, one case per envelope type.
data DebugPayload
  = -- | A @checkpoint@ envelope.
    DebugCheckpoint
      { debugStep :: Int
      -- ^ The step number.
      , debugTimestamp :: Int
      -- ^ The wall-clock time in milliseconds since the epoch.
      , debugCheckpointValue :: Value
      -- ^ The checkpoint payload, in the format of a state snapshot.
      }
  | -- | A @task@ envelope.
    DebugTask
      { debugStep :: Int
      -- ^ The step number.
      , debugTimestamp :: Int
      -- ^ The wall-clock time in milliseconds since the epoch.
      , debugTaskPayload :: TaskPayload
      -- ^ The task start payload.
      }
  | -- | A @task_result@ envelope.
    DebugTaskResult
      { debugStep :: Int
      -- ^ The step number.
      , debugTimestamp :: Int
      -- ^ The wall-clock time in milliseconds since the epoch.
      , debugResultPayload :: TaskPayload
      -- ^ The task result payload.
      }
  deriving stock (Eq, Show)

-- | An event of the @tools@ mode, one case per stage of a tool call.
data ToolCallEvent
  = -- | A tool call started.
    ToolStarted
      { toolCallId :: Text
      -- ^ The identifier of the tool call.
      , toolName :: Text
      -- ^ The name of the tool.
      , toolInput :: Maybe Value
      -- ^ The input of the call, when known.
      }
  | -- | A chunk of output of a running tool call.
    ToolOutputDelta
      { toolCallId :: Text
      -- ^ The identifier of the tool call.
      , toolDelta :: Value
      -- ^ The chunk of output.
      }
  | -- | A tool call finished.
    ToolFinished
      { toolCallId :: Text
      -- ^ The identifier of the tool call.
      , toolOutput :: Value
      -- ^ The final output, possibly a tool message.
      }
  | -- | A tool call failed.
    ToolError
      { toolCallId :: Text
      -- ^ The identifier of the tool call.
      , toolErrorMessage :: Text
      -- ^ The error text.
      }
  deriving stock (Eq, Show)

-- | The stream mode of a part, determined by its payload.
partMode :: StreamPart -> StreamMode
partMode part = case partPayload part of
  PayloadValues _ _ -> StreamValues
  PayloadUpdates _ -> StreamUpdates
  PayloadMessages _ _ -> StreamMessages
  PayloadCustom _ -> StreamCustom
  PayloadCheckpoints _ -> StreamCheckpoints
  PayloadTasks _ -> StreamTasks
  PayloadDebug _ -> StreamDebug
  PayloadTools _ -> StreamTools
