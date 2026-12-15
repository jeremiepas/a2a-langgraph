-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The shared types of the LangGraph graph.
module LangGraph.Types (
    Value,
    StreamMode (..),
    Durability (..),
    defaultDurability
  ) where

import qualified Data.Aeson as Aeson

-- | A JSON value carried by the graph. An alias of Data.Aeson.Value.
type Value = Aeson.Value

-- | How the stream method should emit outputs.
data StreamMode
  = -- | Emit all values in the state after each step, including interrupts.
    StreamValues
  | -- | Emit only the node or task names and the updates returned by the nodes or
    --   tasks after each step, emitting separately the updates of each node or task.
    StreamUpdates
  | -- | Emit an event when a checkpoint is created, in the same format as returned
    --   by @get_state()@.
    StreamCheckpoints
  | -- | Emit events when tasks start and finish, including their results and errors.
    StreamTasks
  | -- | Emit the @checkpoints@ and @tasks@ events for debugging purposes.
    StreamDebug
  | -- | Emit LLM messages token-by-token together with metadata for any LLM
    --   invocations inside nodes or tasks.
    StreamMessages
  | -- | Emit custom data using @StreamWriter@ from inside nodes or tasks.
    StreamCustom
  | -- | Emit events when tool calls start, stream partial output, finish, and fail.
    StreamTools
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The durability mode for the graph execution.
data Durability
  = -- | Changes are persisted synchronously before the next step starts.
    DurabilitySync
  | -- | Changes are persisted asynchronously while the next step executes.
    DurabilityAsync
  | -- | Changes are persisted only when the graph exits.
    DurabilityExit
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The default durability mode for the graph execution: changes are persisted asynchronously
--   while the next step executes.
defaultDurability :: Durability
defaultDurability = DurabilityAsync
