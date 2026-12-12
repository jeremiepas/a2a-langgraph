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
import LangChain.Core.Messages.Content.Anthropic (anthropicTranslator)
import LangChain.Core.Messages.Content.Bedrock (bedrockTranslator)
import LangChain.Core.Messages.Content.BedrockConverse (bedrockConverseTranslator)
import LangChain.Core.Messages.Content.GoogleGenAI (genAITranslator)
import LangChain.Core.Messages.Content.GoogleVertexAI (googleVertexAITranslator)
import LangChain.Core.Messages.Content.Groq (groqTranslator)
import LangChain.Core.Messages.Content.OpenAI (openAITranslator)
import LangChain.Core.Messages.Content.Translate (Translator)

-- | The registered provider translators, keyed by model provider name.
newtype TranslatorRegistry = TranslatorRegistry (Map Text Translator)

-- | The registry of provider translators.
--
-- It holds the seven shipped providers: @openai@, @anthropic@, @bedrock@,
-- @bedrock_converse@, @google_genai@, @google_vertexai@ and @groq@. The
-- LangChain v0 converter is not a provider and is not registered. A lookup for
-- any other name answers 'Nothing', and the message code then falls back to its
-- best-effort parse.
defaultRegistry :: TranslatorRegistry
defaultRegistry =
  TranslatorRegistry $
    Map.fromList
      [ ("openai", openAITranslator)
      , ("anthropic", anthropicTranslator)
      , ("bedrock", bedrockTranslator)
      , ("bedrock_converse", bedrockConverseTranslator)
      , ("google_genai", genAITranslator)
      , ("google_vertexai", googleVertexAITranslator)
      , ("groq", groqTranslator)
      ]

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
