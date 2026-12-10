-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The agent records at the path the serialization change expects.
--
-- This module re-exports the public names of
-- 'LangChain.Core.Callbacks.Agents'. It exists because
-- @a2a-langgraph-core-serialization@ already imports 'AgentAction',
-- 'AgentActionMessageLog' and 'AgentFinish' from this path; new code may
-- import 'LangChain.Core.Callbacks.Agents' directly.
module LangChain.Core.Agents
  ( AgentAction (..)
  -- ^ A tool call decided by an agent, with its tool, input and log.
  , agentAction
  -- ^ Build an agent action from its tool, input and log.
  , AgentActionMessageLog (..)
  -- ^ An agent action that keeps the messages that produced it.
  , AgentStep (..)
  -- ^ One agent action and the observation it returned.
  , AgentFinish (..)
  -- ^ The return values of an agent and its log.
  ) where

import LangChain.Core.Callbacks.Agents
  ( AgentAction (..)
  , AgentActionMessageLog (..)
  , AgentFinish (..)
  , AgentStep (..)
  , agentAction
  )
