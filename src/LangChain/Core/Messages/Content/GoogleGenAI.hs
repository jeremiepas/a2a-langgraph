-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Google GenAI (Gemini) content-block translator.
--
-- Turns grounding metadata into citations and translates Gemini content,
-- tool calls, code execution and refusals into standard blocks.
module LangChain.Core.Messages.Content.GoogleGenAI () where
