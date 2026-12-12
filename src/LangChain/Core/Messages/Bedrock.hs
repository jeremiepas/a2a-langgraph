-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AWS Bedrock content blocks.
--
-- Bedrock wraps a provider's content block in its own envelope. This module adds
-- the bedrock image block and the bedrock document block to
-- 'LangChain.Core.Messages.Content', each carrying the bytes and metadata Bedrock
-- returns.
module LangChain.Core.Messages.Bedrock
  where
