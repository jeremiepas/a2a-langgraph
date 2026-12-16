-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The ephemeral value channel.
--
-- 'EphemeralValue' keeps the value of the step immediately preceding and
-- clears it on the next update, with a guard against more than one write per
-- step. It mirrors @langgraph/channels/ephemeral_value.py@.
module LangGraph.Channels.EphemeralValue () where
