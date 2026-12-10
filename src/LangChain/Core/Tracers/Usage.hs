-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The usage metadata callback handler.
--
-- It follows @callbacks/usage.py@: on every language-model end event it reads
-- the first generation of the first batch and, when that generation is an AI
-- message with usage metadata and a text @model_name@ in its response metadata,
-- adds the usage under that model name.
module LangChain.Core.Tracers.Usage
  ( UsageMetadataHandler
  , newUsageMetadataHandler
  , usageHandler
  , usageMetadata
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Data.Aeson (Value (String))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , LlmResponse (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Messages
  ( AIMessage (..)
  , Message (..)
  , UsageMetadata
  , addUsage
  , messageResponseMetadata
  )

-- | The per-model token usage accumulated from the end events it receives.
newtype UsageMetadataHandler = UsageMetadataHandler
  { usageTotals :: MVar (Map Text UsageMetadata)
  -- ^ The total usage of every model name seen so far.
  }

-- | Build a handler with an empty map.
newUsageMetadataHandler :: IO UsageMetadataHandler
newUsageMetadataHandler = UsageMetadataHandler <$> newMVar Map.empty

-- | Read the usage accumulated so far, keyed by model name.
usageMetadata :: UsageMetadataHandler -> IO (Map Text UsageMetadata)
usageMetadata = readMVar . usageTotals

-- | The callback handler that feeds the accumulator.
--
-- A generation whose message is not an AI message, has no usage metadata or
-- has no text @model_name@ adds no entry. The first usage of a model is stored
-- as is; a later one is added with 'addUsage'.
usageHandler :: UsageMetadataHandler -> CallbackHandler
usageHandler handler =
  CallbackHandler
    { handlerName = "UsageMetadataCallbackHandler"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \case
        EvLlmEnd _ response -> case firstUsage response of
          Just (model, usage) ->
            modifyMVar_ (usageTotals handler) $
              pure . Map.insertWith (\new old -> addUsage (Just old) (Just new)) model usage
          Nothing -> pure ()
        _ -> pure ()
    }

-- | The model name and usage of the first generation of the first batch.
firstUsage :: LlmResponse -> Maybe (Text, UsageMetadata)
firstUsage response = case llmResponseGenerations response of
  ((message@(MessageAI ai) : _) : _) -> do
    usage <- aiUsageMetadata ai
    String model <- Map.lookup "model_name" (messageResponseMetadata message)
    pure (model, usage)
  _ -> Nothing
