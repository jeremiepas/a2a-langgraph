-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Anthropic content blocks.
--
-- Anthropic expects a small set of content blocks. This module adds the image
-- block, the document block, and the tool-use block to
-- 'LangChain.Core.Messages.Content', each shaped the Anthropic Messages API
-- sends back.
module LangChain.Core.Messages.Anthropic
  where
