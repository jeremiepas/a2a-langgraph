-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The binary operator aggregate channel.
--
-- 'BinaryOperatorAggregate' folds each new value into the current value with
-- a caller-supplied operator, with the overwrite rules of the Python source.
-- It mirrors @langgraph/channels/binop.py@.
module LangGraph.Channels.BinaryOperatorAggregate () where
