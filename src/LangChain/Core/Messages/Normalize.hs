-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The content-block normalizer.
--
-- Providers send content blocks in slightly different shapes for the same logical
-- block: a text block here carries its text in one field, an image block there
-- splits its bytes and mime type across two. This module rewrites a provider block
-- into the canonical 'LangChain.Core.Messages.Content' block the message layer
-- understands, so the rest of the pipeline can treat every block uniformly.
module LangChain.Core.Messages.Normalize
  where
