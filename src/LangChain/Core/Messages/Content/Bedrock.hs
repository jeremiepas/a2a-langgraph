-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The AWS Bedrock content-block translator.
--
-- Applies the Anthropic translation and adds the tool calls that live outside
-- the content, with a fallback for non-Claude models.
module LangChain.Core.Messages.Content.Bedrock () where
