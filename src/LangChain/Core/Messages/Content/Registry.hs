-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The translator registry.
--
-- Maps a provider name to the pair of translations for a whole message and a
-- chunk, following the Python registry. The built-in registry is a pure
-- value, so a caller registers its own provider without changing it.
module LangChain.Core.Messages.Content.Registry () where
