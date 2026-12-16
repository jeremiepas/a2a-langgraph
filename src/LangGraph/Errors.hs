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
    GraphError
  ) where

import Control.Exception (Exception)
import Data.Text (Text)
import LangGraph.Types (GraphError)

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

-- | An error of the channels and the loop.
--
-- The errors wrap the shared 'GraphError' of 'LangGraph.Types' rather than
-- defining a second one, and add the error of an empty channel: a channel
-- that was never written is reported by 'EmptyChannel', distinct from an
-- invalid update, so a caller can tell "never written" from "written
-- wrongly".
data LangGraphError
  = -- | A graph error, wrapped as is.
    GraphError GraphError
  | -- | A channel that is empty, because it was never written.
    EmptyChannel
  deriving stock (Eq)

-- | Show the message of a LangGraph error.
instance Show LangGraphError where
  show (GraphError err) = show err
  show EmptyChannel = "The channel is empty."

-- | A LangGraph error can abort a run.
instance Exception LangGraphError
