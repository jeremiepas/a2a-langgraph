-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Content normalisation before a model call.
--
-- Rewrites the OpenAI and LangChain v0 content shapes a message may hold into
-- standard blocks, leaving an already standard message unchanged.
module LangChain.Core.Messages.Content.Normalize () where
