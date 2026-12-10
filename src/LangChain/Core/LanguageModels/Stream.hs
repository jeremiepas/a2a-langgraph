-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The umbrella module of the typed stream of a chat model call.
--
-- This module ports no Python file itself: it re-exports the ports of
-- @libs/core/langchain_core/language_models/chat_model_stream.py@ (the event
-- vocabulary and the stream),
-- @libs/core/langchain_core/language_models/_compat_bridge.py@ (the
-- compatibility bridge),
-- @libs/core/langchain_core/language_models/_finish_reason.py@ (the finish
-- fields) and @libs/core/langchain_core/utils/_gateway.py@ (the gateway) of
-- @langchain-core@ 1.8.6.
--
-- This module re-exports the five modules of the stream cluster:
-- "LangChain.Core.LanguageModels.Stream.Types" for the event and delta sums,
-- "LangChain.Core.LanguageModels.Stream.Model" for the stream, its projections
-- and the assembled message, "LangChain.Core.LanguageModels.Stream.Finish" for
-- the finish fields, "LangChain.Core.LanguageModels.Stream.Bridge" for the
-- compatibility bridge and the message replay, and
-- "LangChain.Core.LanguageModels.Stream.Gateway" for the gateway configuration.
--
-- The module imports the five modules and they never import it back, so the
-- re-export graph stays acyclic.
module LangChain.Core.LanguageModels.Stream
  ( module LangChain.Core.LanguageModels.Stream.Types
  , module LangChain.Core.LanguageModels.Stream.Model
  , module LangChain.Core.LanguageModels.Stream.Finish
  , module LangChain.Core.LanguageModels.Stream.Bridge
  , module LangChain.Core.LanguageModels.Stream.Gateway
  ) where

import LangChain.Core.LanguageModels.Stream.Bridge
import LangChain.Core.LanguageModels.Stream.Finish
import LangChain.Core.LanguageModels.Stream.Gateway
import LangChain.Core.LanguageModels.Stream.Model
import LangChain.Core.LanguageModels.Stream.Types
