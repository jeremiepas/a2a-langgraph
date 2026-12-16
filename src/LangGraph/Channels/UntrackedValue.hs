-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The untracked value channel.
--
-- 'UntrackedValue' stores the last value received and is never checkpointed:
-- its stored form is always absent. It mirrors
-- @langgraph/channels/untracked_value.py@.
module LangGraph.Channels.UntrackedValue () where
