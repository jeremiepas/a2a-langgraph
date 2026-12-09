-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google GenAI (Gemini) content blocks.
--
-- Gemini uses a rich content-block vocabulary: text, images, audio, video, and
-- generic parts. This module adds those arms to 'LangChain.Core.Messages.Content'
-- and is the base for the Google Vertex AI variant
-- 'LangChain.Core.Messages.GoogleVertexAI'.
module LangChain.Core.Messages.GoogleGenAI
  where
