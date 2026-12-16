-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The delta channel.
--
-- 'DeltaChannel' stores only a marker in checkpoints and rebuilds its value
-- by replaying writes through a caller-supplied reducer. It mirrors
-- @langgraph/channels/delta.py@.
module LangGraph.Channels.Delta () where
