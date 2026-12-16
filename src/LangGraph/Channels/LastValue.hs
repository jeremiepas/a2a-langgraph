-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The last value channel and its after-finish variant.
--
-- 'LastValue' holds at most one value per step; 'LastValueAfterFinish' holds
-- the last value but makes it available only after finish. It mirrors
-- @langgraph/channels/last_value.py@.
module LangGraph.Channels.LastValue () where
