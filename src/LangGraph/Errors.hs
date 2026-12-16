-- | The errors of the channels and the loop.
--
-- This module provides the error codes of the graph, the message form of an
-- invalid update, and the channel and loop error values as one error type
-- wrapping the shared 'GraphError' of 'LangGraph.Types' rather than defining
-- a second one, and the 'NodeError' value for an error handler. It mirrors
-- @langgraph/errors.py@.
module LangGraph.Errors () where
