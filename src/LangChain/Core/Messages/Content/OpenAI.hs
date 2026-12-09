-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The OpenAI content-block translator.
--
-- Translates OpenAI Chat Completions and Responses content into standard
-- blocks, and converts standard blocks back to the two request formats.
module LangChain.Core.Messages.Content.OpenAI () where
