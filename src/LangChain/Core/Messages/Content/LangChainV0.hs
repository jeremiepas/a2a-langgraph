-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The LangChain v0 content-block translator.
--
-- Converts the older LangChain multimodal content, with its @source_type@
-- field, into standard blocks.
module LangChain.Core.Messages.Content.LangChainV0 () where
