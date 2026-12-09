-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The token and cost usage tracer.
--
-- It accumulates the input and output tokens and the input and output costs of
-- the runs it observes.
module LangChain.Core.Tracers.Usage
  ( ) where
