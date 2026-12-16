-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The topic channel.
--
-- 'Topic' collects the values of a step: an update is a sequence of writes,
-- each write a list of values, and the channel concatenates the writes,
-- flattening one level. It mirrors @langgraph/channels/topic.py@.
module LangGraph.Channels.Topic () where
