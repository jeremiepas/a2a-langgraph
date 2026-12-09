-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Groq content-block translator.
--
-- Recovers reasoning and executed tools from the additional arguments and
-- translates them with the message tool calls into standard blocks.
module LangChain.Core.Messages.Content.Groq () where
