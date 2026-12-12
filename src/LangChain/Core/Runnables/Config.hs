-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The configuration of a run and the operations that build and check it.
--
-- Holds 'RunnableConfig', its defaults in 'defaultRunnableConfig', and
-- 'ensureConfig', which fills in the defaults of an absent configuration;
-- 'configsForBatch', which copies the configuration once per input of a batch so
-- the run id applies to the first input only; 'configCallbackManager', which
-- builds the callback manager of a configuration from its callbacks, tags,
-- metadata and run identifier; and the 'Error' a failed step raises. The
-- runnables that carry and run with this configuration live in
-- 'LangChain.Core.Runnables.Base'.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Config
  ( -- * The configuration of a run
    RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , -- * A batch of configurations
    configsForBatch
  , -- * The callback manager of a configuration
    configCallbackManager
  , -- * A runnable error
    Error (..)
  ) where

import Control.Exception (Exception)
import Data.Aeson (Value (..))
import Data.Map.Strict (fromList)
import Data.Text (Text)
import LangChain.Core.Runnables.Callbacks
  (CallbackHandler, CallbackManager (..), RunId (..), emptyManager)

-- | The configuration of a run.
--
-- A run may carry the tags that observe it, extra metadata, the callbacks that
-- watch it, a limit on how deep the runnable may recurse to stop a runaway graph,
-- and an optional concurrency limit for its batch and stream work. A call may pass
-- an absent configuration and 'ensureConfig' fills in the defaults.
--
-- The type is parameterized by 'c', the type of a callback, so a configuration
-- can be shared before the callback type is fixed; the runnable layer pins 'c'
-- to 'CallbackHandler' to run with 'LangChain.Core.Runnables.Callbacks'.
data RunnableConfig c = RunnableConfig
  { -- | The maximum depth of a runnable chain before it fails to stop a runaway graph.
    recursionLimit :: !Int
  , -- | The tags of the run, observed by the callbacks and listeners.
    tags :: ![Text]
  , -- | The extra metadata attached to the run.
    metadata :: ![(Text, Text)]
  , -- | The callbacks of the run, of type 'c'. A configuration pins 'c' to
    -- 'CallbackHandler' to run with 'LangChain.Core.Runnables.Callbacks'.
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

-- | The callback manager of a configuration.
--
-- The manager carries the configuration's tags and metadata, and its parent is
-- the run identifier of the configuration when it carries one. The callbacks of
-- the configuration are both the handlers and the inheritable handlers of the
-- manager, so a child run inherits the callbacks it was given.
configCallbackManager :: RunnableConfig CallbackHandler -> CallbackManager
configCallbackManager config =
  emptyManager
    { managerHandlers = callbacks config
    , managerInheritableHandlers = callbacks config
    , managerParentRunId =
        case runId config of
          Just identifier -> Just (RunId identifier)
          Nothing -> Nothing
    , managerTags = tags config
    , managerMetadata =
        fromList (map (\(key, value) -> (key, String value)) (metadata config))
    }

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
