-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The any value channel.
--
-- 'AnyValue' stores the last value received, assuming that all values of one
-- step are equal. It mirrors @langgraph/channels/any_value.py@.
module LangGraph.Channels.AnyValue () where
