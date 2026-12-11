-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The runnable steps of the graph engine and how to run them.
--
-- Holds 'Runnable', 'fromFunction', and 'invoke', which runs a step with a
-- configuration, filling in the defaults of an absent one; the 'ValueRunnable'
-- of a runnable on generic values, and the batching types 'BatchMode' and
-- 'BatchResult'. The configuration the runnables carry lives in
-- 'LangChain.Core.Runnables.Config'.
{-# LANGUAGE RankNTypes #-}

module LangChain.Core.Runnables.Base
  ( -- * A runnable step
    Runnable (..)
  , fromFunction
  , invoke
  , -- * The value runnable and batching
    ValueRunnable
  , BatchMode (..)
  , BatchResult (..)
  ) where

import LangChain.Core.Runnables.Config (Error, RunnableConfig)
import Data.Aeson (Value)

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
