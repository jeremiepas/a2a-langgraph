-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The translator registry.
--
-- Maps a provider name to the translator the provider supplies, following the
-- Python registry. The built-in registry is a pure value, so a caller
-- registers its own provider without changing the value another part of the
-- program holds, and a missing name answers 'Nothing', which the message code
-- turns into its best-effort parse.
module LangChain.Core.Messages.Content.Registry
  ( TranslatorRegistry (..)
  , defaultRegistry
  , lookupTranslator
  , registerTranslator
  , registryProviders
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Content.Translate (Translator)

-- | The registered provider translators, keyed by model provider name.
newtype TranslatorRegistry = TranslatorRegistry (Map Text Translator)

-- | The registry of provider translators.
--
-- The provider modules register their translators here; until then the
-- registry is empty, and every provider lookup falls back to the best-effort
-- parse of the message code, which is how the Python registry reads before its
-- own registrations fill it.
defaultRegistry :: TranslatorRegistry
defaultRegistry = TranslatorRegistry Map.empty

-- | Look up the translator named by a model provider.
lookupTranslator :: Text -> TranslatorRegistry -> Maybe Translator
lookupTranslator provider (TranslatorRegistry registry) = Map.lookup provider registry

-- | Add the translator of one provider name, answering a new registry.
--
-- The given registry value answers every name it answered before, so a caller
-- adds @acme@ without changing the value the library built.
registerTranslator :: Text -> Translator -> TranslatorRegistry -> TranslatorRegistry
registerTranslator provider translator (TranslatorRegistry registry) =
  TranslatorRegistry (Map.insert provider translator registry)

-- | The provider names the registry answers.
registryProviders :: TranslatorRegistry -> [Text]
registryProviders (TranslatorRegistry registry) = Map.keys registry
