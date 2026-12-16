-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The named barrier value channel.
--
-- 'NamedBarrierValue' waits for a set of named values before making the
-- channel available; 'NamedBarrierValueAfterFinish' makes it available only
-- after finish. It mirrors @langgraph/channels/named_barrier_value.py@.
module LangGraph.Channels.NamedBarrierValue () where
