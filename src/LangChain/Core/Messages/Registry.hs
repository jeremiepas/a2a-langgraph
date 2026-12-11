-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The translator registry.
--
-- The content-blocks change adds the multimodal and tool-call arms the providers
-- use, each with its own JSON form. Rather than ask the message layer which
-- translator to use, this module keeps one translator per block type, keyed by
-- the block's type, and returns the translator for a block on demand. Adding a
-- provider's arm is then a matter of registering another entry.
module LangChain.Core.Messages.Registry
  where
