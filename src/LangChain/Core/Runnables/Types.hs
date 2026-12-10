-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The core of the runnable layer: a 'Runnable' is one step of a graph. It
-- takes a value and produces a value, and carries the configuration that runs
-- with it.
--
-- This module is self-contained: it defines the configuration the runnables
-- depend on and the operations that build and run them. The richer configuration
-- lives in 'LangChain.Core.Runnables.Config', and the callback and listener types
-- live in 'LangChain.Core.Runnables.Callbacks'; the types here keep 'callbacks'
-- polymorphic in the callback type so this module builds before those are written.
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module LangChain.Core.Runnables.Types
  ( -- * The configuration of a run
    RunnableConfig (..)
  , defaultRunnableConfig
  , ensureConfig
  , -- * A runnable step
    Runnable (..)
  , Error (..)
  , fromFunction
  , invoke
  , -- * The value runnable
    ValueRunnable
  , -- * Batching
    BatchMode (..)
  , BatchResult (..)
  ) where

import Data.Aeson (Value)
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

-- | A runnable error.
--
-- The 'invoke' of a 'Runnable' returns the output of the step on the right, or
-- this error on the left, so a failure propagates unchanged through a run.
data Error = Error
  { -- | The message of the error.
    unError :: !Text
  }
  deriving stock (Eq, Show)

-- | One step of a graph: it takes a value and produces a value.
--
-- The 'run' field is the optional configuration the runnable was created with,
-- and 'invoke' runs the step with a configuration, filling in the defaults of an
-- absent one. Invoking returns the output of the step, or the error it raised.
data Runnable i o = Runnable
  { -- | The optional configuration the runnable was created with.
    run :: !(Maybe (forall c. RunnableConfig c))
  , -- | The step the runnable runs: it takes a value and a configuration and
    -- returns the output of the step on the right, or the error it raised on the
    -- left, unchanged. The 'invoke' wrapper fills in the defaults of an absent
    -- configuration before calling it.
    step :: !(i -> forall c. RunnableConfig c -> Either Error o)
  }

-- | Wrap a plain function as a 'Runnable'.
--
-- The runnable is created with no configuration and ignores the configuration it
-- is invoked with, so it runs the function on the input and returns its result.
fromFunction :: (i -> o) -> Runnable i o
fromFunction function = Runnable Nothing (\input _config -> Right (function input))

-- | Run a 'Runnable' with a value and a configuration.
--
-- The value is passed to the runnable's step together with the configuration, and
-- the result is the output of the step on the right, or the error it raised on the
-- left, unchanged. The configuration is not merged with the runnable's stored one;
-- the configuration passed here is the one the step runs with.
invoke :: forall i o. Runnable i o -> (forall c. RunnableConfig c) -> i -> Either Error o
invoke runnable config input = case runnable of
  Runnable _ stepFn -> stepFn input config

-- | A 'Runnable' that takes and returns a 'Value'.
--
-- The 'Value' is the generic value of "aeson", which stands in for the generic
-- value of "data-data" (the original LangGraph type), since "data-data" is not
-- available to build this package here.
type ValueRunnable = Runnable Value Value

-- | How a batch of values runs.
data BatchMode
  = -- | Run the whole batch as one unit, all values concurrently.
    BatchAll
  | -- | Run the batch one value at a time, in the order of the batch.
    BatchEach
  | -- | Let the runnable choose how to run the batch.
    BatchDefault
  deriving stock (Eq, Show)

-- | The result of a batch.
--
-- One slot holds the output of one value, and a failed slot holds the error that
-- value raised, so a single failure leaves its slot failed without stopping the
-- others.
data BatchResult o = BatchResult
  { -- | The outcome of each value, in the order of the batch.
    batchResults :: ![Either Error o]
  }
  deriving stock (Eq, Show)
