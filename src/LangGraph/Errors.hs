-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The errors of the channels and the loop.
--
-- This module provides the error codes of the graph, the message form of an
-- invalid update, and the channel and loop error values as one error type
-- wrapping the shared 'GraphError' of 'LangGraph.Types' rather than defining
-- a second one, and the 'NodeError' value for an error handler. It mirrors
-- @langgraph/errors.py@.
module LangGraph.Errors (
    ErrorCode (..),
    errorCodeName,
    withTroubleshooting,
    LangGraphError (..),
    GraphError (..),
    UnknownInterruptReason (..),
    NodeError (..),
    isBubbleUp
  ) where

import Control.Exception (Exception, SomeException, displayException, fromException)
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Checkpoint.Serde.Base (SerdeError)
import LangGraph.Types (Command, GraphError (..))

-- | An error code of the graph, mirroring the Python 'ErrorCode' of
--   @langgraph/errors.py@.
data ErrorCode
  = -- | The graph exceeded its recursion limit.
    GraphRecursionLimit
  | -- | The update of a channel with an invalid set of updates.
    InvalidConcurrentGraphUpdate
  | -- | A node returned a value that is not a valid update for the graph.
    InvalidGraphNodeReturnValue
  | -- | A node returned more than one subgraph to route to.
    MultipleSubgraphs
  | -- | An invalid chat history.
    InvalidChatHistory
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The name of an error code, as rendered by Python: the value of the
--   corresponding member of the Python 'ErrorCode' of @langgraph/errors.py@.
errorCodeName :: ErrorCode -> Text
errorCodeName GraphRecursionLimit = "GRAPH_RECURSION_LIMIT"
errorCodeName InvalidConcurrentGraphUpdate = "INVALID_CONCURRENT_GRAPH_UPDATE"
errorCodeName InvalidGraphNodeReturnValue = "INVALID_GRAPH_NODE_RETURN_VALUE"
errorCodeName MultipleSubgraphs = "MULTIPLE_SUBGRAPHS"
errorCodeName InvalidChatHistory = "INVALID_CHAT_HISTORY"

-- | The message form of an error: the message followed by the line that
--   points to the troubleshooting guide of the error code, mirroring the
--   Python 'create_error_message'.
withTroubleshooting :: ErrorCode -> Text -> Text
withTroubleshooting code message = message <> "\n" <> troubleshootingLine code

-- | The troubleshooting line of an error code.
troubleshootingLine :: ErrorCode -> Text
troubleshootingLine code =
  "For troubleshooting, visit: https://docs.langchain.com/oss/python/langgraph/errors/"
    <> errorCodeName code

-- | The reason an interrupt match is unknown.
--
-- The Python name of the reason is rendered by 'show': @not_pending@,
-- @empty_map@ or @ambiguous@.
data UnknownInterruptReason
  = -- | The interrupted identifier was not pending.
    UnknownInterruptNotPending
  | -- | The answer was an empty map of identifiers.
    UnknownInterruptEmptyMap
  | -- | The answer matched several interrupts at once.
    UnknownInterruptAmbiguous
  deriving stock (Eq, Ord, Enum, Bounded)

-- | Show the Python name of an unknown interrupt reason.
instance Show UnknownInterruptReason where
  show UnknownInterruptNotPending = "not_pending"
  show UnknownInterruptEmptyMap = "empty_map"
  show UnknownInterruptAmbiguous = "ambiguous"

-- | An error of the channels and the loop.
--
-- The errors wrap the shared 'GraphError' of 'LangGraph.Types' rather than
-- defining a second one, and add the errors the channels and the loop raise:
-- an empty channel that was never written; an empty input; a drained run with
-- its reason; a task the executor cannot find; an unknown interrupt with its
-- match reason, the interrupt identifiers of the answer and the identifiers
-- still pending; a command addressed to a parent graph; a node cancelled
-- because its body cancelled itself; a channel that cannot restore its stored
-- form; and a delta channel whose history is missing.
data LangGraphError
  = -- | A graph error, wrapped as is.
    GraphError GraphError
  | -- | A channel that is empty, because it was never written.
    EmptyChannel
  | -- | A run that started with an empty input.
    EmptyInput
  | -- | A run that was drained, with the reason it was drained.
    GraphDrained !Text
  | -- | A task the executor cannot find.
    TaskNotFound !Text
  | -- | An unknown interrupt, with its match reason, the interrupt identifiers
    --   of the answer and the identifiers still pending.
    UnknownInterrupt UnknownInterruptReason [Text] [Text]
  | -- | A command addressed to a parent graph.
    ParentCommand Command
  | -- | A node cancelled because its body cancelled itself, with the node name.
    NodeCancelled !Text
  | -- | A channel that cannot restore its stored form, with the channel name
    --   and the serializer error.
    ChannelRestoreFailed !Text SerdeError
  | -- | A delta channel whose history is missing, with the names of the
    --   channels that need a history.
    DeltaHistoryMissing [Text]
  deriving stock (Eq)

-- | Show the message of a LangGraph error.
instance Show LangGraphError where
  show (GraphError err) = show err
  show EmptyChannel = "The channel is empty."
  show EmptyInput = "Empty input"
  show (GraphDrained reason) = "Graph drained: " ++ Text.unpack reason
  show (TaskNotFound taskId) = "Task with id " ++ Text.unpack taskId ++ " not found"
  show (UnknownInterrupt reason answerIds pendingIds) =
    "Unknown interrupt with reason " ++ show reason
      ++ ": answer " ++ show answerIds ++ ", pending " ++ show pendingIds
  show (ParentCommand command) = "Command addressed to a parent graph: " ++ show command
  show (NodeCancelled name) = "Node " ++ Text.unpack name ++ " was cancelled"
  show (ChannelRestoreFailed name serdeError) =
    "Channel " ++ Text.unpack name ++ " cannot be restored: " ++ show serdeError
  show (DeltaHistoryMissing channels) =
    "Delta history missing for channels: " ++ show channels

-- | A LangGraph error can abort a run.
instance Exception LangGraphError

-- | An error of a node, carrying the failed node's name and its exception.
--
-- An error handler receives this value when a node raises an exception.
data NodeError = NodeError
  { -- | The name of the node that failed.
    nodeErrorName :: Text
  , -- | The exception the node raised.
    nodeErrorException :: SomeException
  }

-- | Show the message of a node error.
instance Show NodeError where
  show (NodeError name exception) =
    "Node " ++ Text.unpack name ++ " raised: " ++ displayException exception

-- | A node error can abort a run.
instance Exception NodeError

-- | Whether an exception is a bubble-up signal rather than a failure: a
--   'GraphInterrupt', raised as is or wrapped in a 'LangGraphError', or a
--   command addressed to a parent graph. It mirrors the Python
--   @isinstance(exc, GraphBubbleUp)@ test, so the runner and the executor never
--   treat such a signal as a failure.
isBubbleUp :: SomeException -> Bool
isBubbleUp e =
  maybe False isInterrupt (fromException e) || maybe False isSignal (fromException e)
  where
    isInterrupt (GraphInterrupt _) = True
    isInterrupt _ = False
    isSignal (ParentCommand _) = True
    isSignal (GraphError err) = isInterrupt err
    isSignal _ = False
