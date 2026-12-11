-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The langchain-format v0 content blocks.
--
-- The langchain-format v0 protocol is the intermediate JSON the message layer
-- itself serializes to. This module adds the v0 arms to
-- 'LangChain.Core.Messages.Content' so the layer can round-trip a block to and
-- from the format its own persistence uses.
module LangChain.Core.Messages.LangChainV0
  where
