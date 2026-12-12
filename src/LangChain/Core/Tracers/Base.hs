-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracer interface and its base implementation.
--
-- A tracer declares the events it reports. The base tracer opens and closes runs
-- through the core, creating and completing runs, and reports token and retry
-- events. The run builder lives in 'LangChain.Core.Tracers.Core' and owns the run
-- map and the order map; this module supplies the hooks and the callback adapter
-- that wrap it.
--
-- A 'TracerHooks' record holds one hook per start, end and error of a run, the
-- run-create and run-update hooks, and the persist operation called once per
-- completed root run. 'defaultTracerHooks' makes every hook except persist do
-- nothing. A 'Tracer' pairs a name, a core and its hooks, and 'tracerHandler'
-- turns it into a 'CallbackHandler' that a run manager can dispatch events to.
--
-- A run is one unit of traced work (see "LangChain.Core.Tracers.Schemas"); the
-- tracer turns each start event into a run, attaches it to its parent and
-- hands each completed root run, with its children, to the persist hook.
module LangChain.Core.Tracers.Base
  ( module LangChain.Core.Tracers.Core
  , TracerHooks (..)
  , defaultTracerHooks
  , Tracer (..)
  , BaseTracer
  , newTracer
  , newTracerWith
  , runMap
  , orderMap
  , tracerHandler
  ) where

import Control.Monad (void, when)
import Data.Map.Strict (Map)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Tracers.Core
import LangChain.Core.Tracers.Schemas (Run (..), runTypeFromName)

-- | The hooks of a tracer.
--
-- Every hook receives the run as the core holds it after the event. Every hook
-- except 'onPersistRun' defaults to doing nothing in 'defaultTracerHooks'.
data TracerHooks = TracerHooks
  { onPersistRun :: Run -> IO ()
  -- ^ Called once with every completed root run.
  , onRunCreate :: Run -> IO ()
  -- ^ Called when a run enters the run map.
  , onRunUpdate :: Run -> IO ()
  -- ^ Called when a run leaves the run map.
  , onLlmStartRun :: Run -> IO ()
  -- ^ Called after an LLM start.
  , onChatModelStartRun :: Run -> IO ()
  -- ^ Called after a chat model start.
  , onLlmEndRun :: Run -> IO ()
  -- ^ Called after an LLM end.
  , onLlmErrorRun :: Run -> IO ()
  -- ^ Called after an LLM error.
  , onChainStartRun :: Run -> IO ()
  -- ^ Called after a chain start.
  , onChainEndRun :: Run -> IO ()
  -- ^ Called after a chain end.
  , onChainErrorRun :: Run -> IO ()
  -- ^ Called after a chain error.
  , onToolStartRun :: Run -> IO ()
  -- ^ Called after a tool start.
  , onToolEndRun :: Run -> IO ()
  -- ^ Called after a tool end.
  , onToolErrorRun :: Run -> IO ()
  -- ^ Called after a tool error.
  , onRetrieverStartRun :: Run -> IO ()
  -- ^ Called after a retriever start.
  , onRetrieverEndRun :: Run -> IO ()
  -- ^ Called after a retriever end.
  , onRetrieverErrorRun :: Run -> IO ()
  -- ^ Called after a retriever error.
  }

-- | Hooks that do nothing except the given persist operation.
defaultTracerHooks :: (Run -> IO ()) -> TracerHooks
defaultTracerHooks persist =
  TracerHooks
    { onPersistRun = persist
    , onRunCreate = skip
    , onRunUpdate = skip
    , onLlmStartRun = skip
    , onChatModelStartRun = skip
    , onLlmEndRun = skip
    , onLlmErrorRun = skip
    , onChainStartRun = skip
    , onChainEndRun = skip
    , onChainErrorRun = skip
    , onToolStartRun = skip
    , onToolEndRun = skip
    , onToolErrorRun = skip
    , onRetrieverStartRun = skip
    , onRetrieverEndRun = skip
    , onRetrieverErrorRun = skip
    }
  where
    skip _ = pure ()

-- | A tracer: a name, the core that owns its run map and its hooks.
data Tracer = Tracer
  { tracerName :: !Text
  -- ^ The name of the tracer, also the name of its callback handler.
  , tracerCore :: !TracerCore
  -- ^ The run builder with the run map and the order map.
  , tracerHooks :: !TracerHooks
  -- ^ The hooks the tracer calls.
  }

-- | The name Python gives a tracer.
type BaseTracer = Tracer

-- | Build a tracer with a fresh core.
newTracer :: Text -> TracerHooks -> IO Tracer
newTracer name hooks = do
  core <- newTracerCore
  pure (newTracerWith name core hooks)

-- | Build a tracer over an existing core, so that two tracers share their maps.
newTracerWith :: Text -> TracerCore -> TracerHooks -> Tracer
newTracerWith = Tracer

-- | Read the live run map of a tracer.
runMap :: Tracer -> IO (Map RunId Run)
runMap = coreRunMap . tracerCore

-- | Read the order map of a tracer.
orderMap :: Tracer -> IO (Map RunId (RunId, Text))
orderMap = coreOrderMap . tracerCore

-- | The callback handler of a tracer.
--
-- The handler raises the failures of the tracer, such as a refusal for an
-- unknown run, so that the caller sees a tracer error.
tracerHandler :: Tracer -> CallbackHandler
tracerHandler tracer =
  CallbackHandler
    { handlerName = tracerName tracer
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = True
    , handlerOn = dispatch tracer
    }

dispatch :: Tracer -> CallbackEvent -> IO ()
dispatch (Tracer _ core hooks) = \case
  EvLlmStart meta serialized prompts ->
    createLlmRun core meta serialized prompts >>= begin (onLlmStartRun hooks)
  EvChatModelStart meta serialized _ prompts _ _ _ ->
    createLlmRun core meta serialized (concat prompts) >>= begin (onChatModelStartRun hooks)
  EvLlmNewToken meta token chunk ->
    void (llmRunWithTokenEvent core (eventRunId meta) token chunk)
  EvLlmEnd meta response ->
    completeLlmRun core (eventRunId meta) response >>= finish (onLlmEndRun hooks)
  EvLlmError meta failure _ ->
    erroredLlmRun core (eventRunId meta) failure >>= finish (onLlmErrorRun hooks)
  EvChainStart meta serialized inputs ->
    createChainRun core meta (eventRunType meta >>= runTypeFromName) serialized inputs >>= begin (onChainStartRun hooks)
  EvChainEnd meta outputs ->
    completeChainRun core (eventRunId meta) outputs Nothing >>= finish (onChainEndRun hooks)
  EvChainError meta failure ->
    erroredChainRun core (eventRunId meta) Nothing failure >>= finish (onChainErrorRun hooks)
  EvToolStart meta serialized input structured ->
    createToolRun core meta serialized input structured >>= begin (onToolStartRun hooks)
  EvToolEnd meta output ->
    completeToolRun core (eventRunId meta) output >>= finish (onToolEndRun hooks)
  EvToolError meta failure ->
    erroredToolRun core (eventRunId meta) failure >>= finish (onToolErrorRun hooks)
  EvRetrieverStart meta serialized query ->
    createRetrievalRun core meta serialized query >>= begin (onRetrieverStartRun hooks)
  EvRetrieverEnd meta documents ->
    completeRetrievalRun core (eventRunId meta) documents >>= finish (onRetrieverEndRun hooks)
  EvRetrieverError meta failure ->
    erroredRetrievalRun core (eventRunId meta) failure >>= finish (onRetrieverErrorRun hooks)
  EvRetry meta state ->
    void (llmRunWithRetryEvent core (eventRunId meta) state)
  _ -> pure ()
  where
    begin :: (Run -> IO ()) -> Run -> IO ()
    begin hook run = do
      attached <- startTrace core run
      onRunCreate hooks attached
      hook attached
    finish :: (Run -> IO ()) -> Run -> IO ()
    finish hook run = do
      finished <- finishRun core run
      onRunUpdate hooks finished
      hook finished
      when (runParentId finished == Nothing) (onPersistRun hooks finished)
