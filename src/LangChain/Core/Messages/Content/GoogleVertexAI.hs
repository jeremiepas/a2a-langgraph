-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google Vertex AI content-block translator.
--
-- Re-exports the Google GenAI translation under the Vertex AI provider name.
-- This module holds no translation of its own.
module LangChain.Core.Messages.Content.GoogleVertexAI
  ( googleVertexAITranslator
  ) where

import LangChain.Core.Messages.Content.GoogleGenAI (genAITranslator)
import LangChain.Core.Messages.Content.Translate (Translator)

-- | The translator of the Google Vertex AI provider.
--
-- It is the Google GenAI translator itself, not a copy of it.
googleVertexAITranslator :: Translator
googleVertexAITranslator = genAITranslator
