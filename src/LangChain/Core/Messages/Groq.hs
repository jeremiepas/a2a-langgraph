-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Groq content blocks.
--
-- Groq expects a document block for its multi-modal input. This module adds the
-- document arm to 'LangChain.Core.Messages.Content'.
module LangChain.Core.Messages.Groq
  where
