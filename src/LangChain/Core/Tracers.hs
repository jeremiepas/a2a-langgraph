-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer layer of @langchain-core@.
--
-- This umbrella re-exports the public names of the submodules: the run schema,
-- the base tracer, the standard-out tracer, the run collector, the token usage
-- handler, the tracing blocks, the exporter interface, the OpenTelemetry
-- exporter and the evaluation tracer. The run-log names of the event-stream
-- layer are not part of it.
--
-- A run is one unit of traced work (a model call, a chain, a tool call or a
-- retrieval) with its times, inputs, outputs, error, tags, metadata and child
-- runs; the tracers build the tree of runs from callback events.
--
-- The blocks 'withTracing', 'withRunCollector' and 'withUsageMetadata' take a
-- configuration and give the action a new one that carries their handler,
-- because Haskell has no context variable to set and reset: the caller's
-- configuration is a value and stays unchanged after the block.
--
-- The LangSmith client and its hosted service are not part of this library;
-- 'Exporter' and 'RunEvaluator' are hooks a caller connects to one.
module LangChain.Core.Tracers
  ( -- * The run record
    Run (..)
  , RunType (..)
  , RunEvent (..)
  , newRun
  , runMetadata
  , runElapsed

    -- * The base tracer
  , Tracer (..)
  , BaseTracer
  , TracerHooks (..)
  , defaultTracerHooks
  , newTracer
  , newTracerWith
  , runMap
  , orderMap
  , tracerHandler
  , TracerError (..)
  , tracerErrorMessage

    -- * The console tracer
  , functionCallbackHandler
  , consoleCallbackHandler
  , elapsed
  , renderJson
  , breadcrumbs

    -- * The run collector
  , RunCollector (..)
  , newRunCollector
  , runCollectorTracer

    -- * The usage handler
  , UsageMetadataHandler
  , newUsageMetadataHandler
  , usageMetadata
  , usageHandler
  , withUsageMetadata

    -- * The tracing blocks
  , withTracing
  , withRunCollector
  , withRunCollectorFor
  , withHandler

    -- * The exporter interface
  , Exporter (..)
  , ExporterSettings (..)
  , defaultExporterSettings
  , ExporterTracer (..)
  , newExporterTracer
  , copyWithMetadataDefaults
  , waitForExporter

    -- * The OpenTelemetry exporter
  , Span (..)
  , SpanKind (..)
  , SpanStatus (..)
  , Attribute (..)
  , SpanSink (..)
  , otelExporter
  , otelAttributes

    -- * The evaluator interface
  , EvaluationResult (..)
  , RunEvaluator
  , EvaluationSettings (..)
  , EvaluatorTracer (..)
  , newEvaluatorTracer
  ) where

import LangChain.Core.Tracers.Base
import LangChain.Core.Tracers.Context
import LangChain.Core.Tracers.Evaluation
import LangChain.Core.Tracers.Exporter
import LangChain.Core.Tracers.OpenTelemetry
import LangChain.Core.Tracers.RunCollector
import LangChain.Core.Tracers.Schemas
import LangChain.Core.Tracers.StdOut
import LangChain.Core.Tracers.Usage
