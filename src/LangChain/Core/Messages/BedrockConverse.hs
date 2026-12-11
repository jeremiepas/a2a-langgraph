-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AWS Bedrock Converse content blocks.
--
-- The Converse API is Bedrock's higher-level endpoint. Its content blocks differ
-- from the raw Bedrock blocks: an image block, a document block, an audio block,
-- and a video block. This module adds those arms to
-- 'LangChain.Core.Messages.Content'.
module LangChain.Core.Messages.BedrockConverse
  where
