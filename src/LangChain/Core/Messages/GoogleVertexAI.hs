-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google Vertex AI content blocks.
--
-- Vertex AI is Google's managed entry point to Gemini. Its content blocks are the
-- same logical arms as 'LangChain.Core.Messages.GoogleGenAI' but serialized under
-- Vertex's field names. This module adds those arms to
-- 'LangChain.Core.Messages.Content'.
module LangChain.Core.Messages.GoogleVertexAI
  where
