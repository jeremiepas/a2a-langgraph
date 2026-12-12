-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The configuration of a run and the operations that build and check it.
--
-- Holds 'RunnableConfig', its defaults in 'defaultRunnableConfig', and
-- 'ensureConfig', which fills in the defaults of an absent configuration;
-- 'configsForBatch', which copies the configuration once per input of a batch so
-- the run id applies to the first input only; and the 'Error' a failed step
-- raises. The runnables that carry and run with this configuration live in
-- 'LangChain.Core.Runnables.Base'.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Config
  ( -- * The configuration of a run
    RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , -- * A batch of configurations
    configsForBatch
  , -- * A runnable error
    Error (..)
  ) where

import Control.Exception (Exception)
import Data.Text (Text)

-- | The configuration of a run.
--
-- A run may carry the tags that observe it, extra metadata, the callbacks that
-- watch it, a limit on how deep the runnable may recurse to stop a runaway graph,
-- and an optional concurrency limit for its batch and stream work. A call may pass
-- an absent configuration and 'ensureConfig' fills in the defaults.
--
-- The type is parameterized by 'c', the type of a callback, so 'callbacks' can
-- stand in for the real callback type of 'LangChain.Core.Runnables.Callbacks'
-- before that module is written.
data RunnableConfig c = RunnableConfig
  { -- | The maximum depth of a runnable chain before it fails to stop a runaway graph.
    recursionLimit :: !Int
  , -- | The tags of the run, observed by the callbacks and listeners.
    tags :: ![Text]
  , -- | The extra metadata attached to the run.
    metadata :: ![(Text, Text)]
  , -- | The callbacks of the run, of type 'c'. The placeholder type keeps the
    -- module free of the real callback type until 'LangChain.Core.Runnables.Callbacks'
    -- exists.
    callbacks :: ![c]
  , -- | The optional concurrency limit of the run's batch and stream work.
    concurrencyLimit :: !(Maybe Int)
  , -- | The optional id of the run, so the callbacks and listeners can tell the
    -- run apart; a batch copies the configuration per input and applies the run
    -- id to the first input only.
    runId :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The configuration a run gets when none is supplied.
--
-- It bounds a chain to a recursion of '25', carries no tags, metadata, callbacks
-- or concurrency limit, so the common case of a single invocation needs nothing.
defaultRunnableConfig :: forall c. RunnableConfig c
defaultRunnableConfig = RunnableConfig
  { recursionLimit = 25
  , tags = []
  , metadata = []
  , callbacks = []
  , concurrencyLimit = Nothing
  , runId = Nothing
  }

-- | Fill in the defaults of an absent configuration.
--
-- An absent configuration ('Nothing') becomes 'defaultRunnableConfig'. A supplied
-- configuration ('Just') is returned as is, so a run keeps the configuration it
-- was given.
--
-- The result is polymorphic in the callback type, so the caller chooses the type
-- of the callbacks it runs with.
ensureConfig :: Maybe (forall c. RunnableConfig c) -> forall c. RunnableConfig c
ensureConfig Nothing = defaultRunnableConfig
ensureConfig (Just config) = config

-- | Copy the configuration once per input of a batch.
--
-- The first input keeps the configuration, including its run id, and each of the
-- remaining inputs gets a copy with the run id dropped, so the run id applies to
-- the first element only. The result is empty when the batch is empty.
configsForBatch :: RunnableConfig c -> [i] -> [RunnableConfig c]
configsForBatch _ [] = []
configsForBatch config (_:inputs) = config : map (const (config { runId = Nothing })) inputs

-- | A runnable error.
--
-- The 'invoke' of a 'LangChain.Core.Runnables.Base.Runnable' returns the output
-- of the step on the right, or this error on the left, so a failure propagates
-- unchanged through a run.
data Error = Error
  { -- | The message of the error.
    unError :: !Text
  }
  deriving stock (Eq, Show)

-- | An 'Error' is an exception, so a batch that runs with 'RaiseOnError' can
-- rethrow the error a step raised.
instance Exception Error
