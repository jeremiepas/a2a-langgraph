-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The run-collector tracer.
--
-- It persists every completed root run into an ordered list, in completion
-- order, and sets the reference example identifier of each collected run to the
-- example identifier the collector was built with. The child runs of a
-- collected run are kept inside it. Use it through
-- 'LangChain.Core.Tracers.Context.withRunCollector', which hands the action a
-- new configuration carrying the collector and leaves the caller's unchanged.
module LangChain.Core.Tracers.RunCollector
  ( RunCollector (..)
  , newRunCollector
  , runCollectorTracer
  , collectedRuns
  ) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.UUID (UUID)
import LangChain.Core.Tracers.Base (Tracer, defaultTracerHooks, newTracer)
import LangChain.Core.Tracers.Schemas (Run (..))

-- | A collector of completed root runs.
data RunCollector = RunCollector
  { collectorExampleId :: !(Maybe UUID)
  -- ^ The reference example identifier set on every collected run.
  , collectorRuns :: !(IORef [Run])
  -- ^ The collected runs, newest first.
  , collectorTracer :: !Tracer
  -- ^ The tracer that feeds the collector.
  }

-- | Build a collector with an empty list, for the given reference example
-- identifier.
newRunCollector :: Maybe UUID -> IO RunCollector
newRunCollector exampleId = do
  runs <- newIORef []
  tracer <-
    newTracer
      "run_collector"
      (defaultTracerHooks (\run -> modifyIORef' runs (run {runReferenceExampleId = exampleId} :)))
  pure (RunCollector exampleId runs tracer)

-- | The tracer of a collector, to add to a callback configuration.
runCollectorTracer :: RunCollector -> Tracer
runCollectorTracer = collectorTracer

-- | The runs collected so far, in completion order.
collectedRuns :: RunCollector -> IO [Run]
collectedRuns = fmap reverse . readIORef . collectorRuns
