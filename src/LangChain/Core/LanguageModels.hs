-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The language-model interface behind one import.
--
-- This module ports the re-export surface of
-- @libs/core/langchain_core/language_models/__init__.py@ of @langchain-core@
-- 1.8.6. It gathers the base model and its token counter, the chat model record
-- and its call surface, the structured-output wrapper, the model profile and
-- the scripted fake models.
--
-- The base 'LangChain.Core.LanguageModels.Base.ChatModelError' is not exported
-- from this umbrella: the same name denotes the tool-binding and structured
-- output failure of 'LangChain.Core.LanguageModels.ChatModels', which is the
-- one a caller of a chat model handles. Import the base module directly to
-- name the token-counting failure.
module LangChain.Core.LanguageModels
  ( module LangChain.Core.LanguageModels.Base
  , module LangChain.Core.LanguageModels.ChatModels
  , module LangChain.Core.LanguageModels.Structured
  , module LangChain.Core.LanguageModels.ModelProfile
  , module LangChain.Core.LanguageModels.Fake
  ) where

import LangChain.Core.LanguageModels.Base hiding (ChatModelError)
import LangChain.Core.LanguageModels.ChatModels
import LangChain.Core.LanguageModels.Fake
import LangChain.Core.LanguageModels.ModelProfile
import LangChain.Core.LanguageModels.Structured hiding
  ( StructuredOptions (..)
  , StructuredOutput (..)
  , StructuredStrategy (..)
  , defaultStructuredOptions
  )
