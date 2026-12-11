-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The provider content-block translators.
--
-- Every provider speaks a different JSON vocabulary for a content block. This
-- module holds the per-block translators that map a 'LangChain.Core.Messages.Content'
-- block to the JSON object the provider's API expects, plus the shared registry
-- 'LangChain.Core.Messages.Registry' that hands the right translator to a block by
-- its type. The translators live here so the message layer stays provider-agnostic
-- and the provider modules stay small.
module LangChain.Core.Messages.Translate
  where
