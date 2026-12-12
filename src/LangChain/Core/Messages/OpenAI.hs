-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The OpenAI content blocks.
--
-- The content-blocks change adds the multimodal and tool-call arms the providers
-- use. OpenAI is the reference provider: a text block, an image block that carries
-- its bytes inline or as a URL, a document block, and a tool-call block that
-- records the named tool and the arguments the model asked for. This module adds
-- those arms to 'LangChain.Core.Messages.Content'.
module LangChain.Core.Messages.OpenAI
  where
