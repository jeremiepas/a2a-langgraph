-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The evaluator interface and the evaluator tracer.
--
-- It follows @langchain_core/tracers/evaluation.py@ as a hook, without any
-- client of the LangSmith service: a 'RunEvaluator' receives a completed root run
-- and its reference example, and returns 'EvaluationResult' values that the
-- tracer hands, with the run, to a result sink.
module LangChain.Core.Tracers.Evaluation
  ( EvaluationResult (..)
  , RunEvaluator
  , EvaluationSettings (..)
  , defaultEvaluationSettings
  , EvaluatorTracer (..)
  , newEvaluatorTracer
  , evaluationLog
  ) where

import Control.Monad (forM, unless)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.UUID (UUID)
import LangChain.Core.Callbacks.Base (RunId (..))
import LangChain.Core.Tracers.Base (Tracer, defaultTracerHooks, newTracer)
import LangChain.Core.Tracers.Schemas (Run (..))

-- | The result of one evaluator on one run.
data EvaluationResult = EvaluationResult
  { evaluationKey :: !Text
  -- ^ The key of the metric.
  , evaluationScore :: !(Maybe Value)
  -- ^ The score of the metric.
  , evaluationValue :: !(Maybe Value)
  -- ^ The value of the metric.
  , evaluationComment :: !(Maybe Text)
  -- ^ The comment on the result.
  , evaluationCorrection :: !(Maybe Value)
  -- ^ The correction proposed by the evaluator.
  , evaluationTargetRunId :: !(Maybe RunId)
  -- ^ The run the result is about, when it is not the evaluated run.
  , evaluationSourceRunId :: !(Maybe RunId)
  -- ^ The run that produced the result.
  , evaluationEvaluatorInfo :: !(Map Text Value)
  -- ^ Information about the evaluator.
  }
  deriving (Eq, Show)

-- | An evaluator: it receives a completed root run and, when the run has a
-- reference example and the lookup gives one, the example as a JSON value.
type RunEvaluator = Run -> Maybe Value -> IO [EvaluationResult]

-- | The settings of an evaluator tracer.
data EvaluationSettings = EvaluationSettings
  { evaluationSkipUnfinished :: !Bool
  -- ^ Skip a run with no outputs or an empty output object.
  , evaluationLookupExample :: UUID -> IO (Maybe Value)
  -- ^ Read a reference example by its identifier.
  , evaluationSink :: Run -> [EvaluationResult] -> IO ()
  -- ^ Receives each evaluated run with the results of every evaluator.
  }

-- | Settings that skip unfinished runs, find no example and drop the results.
defaultEvaluationSettings :: EvaluationSettings
defaultEvaluationSettings =
  EvaluationSettings
    { evaluationSkipUnfinished = True
    , evaluationLookupExample = const (pure Nothing)
    , evaluationSink = \_ _ -> pure ()
    }

-- | A tracer that applies evaluators to every completed root run.
data EvaluatorTracer = EvaluatorTracer
  { evaluatorTracer :: !Tracer
  -- ^ The tracer to add to a callback configuration.
  , evaluatorLog :: !(IORef [((RunId, Maybe UUID), [EvaluationResult])])
  -- ^ The results of each evaluated @(run, example)@ pair, newest first.
  }

-- | Build an evaluator tracer.
--
-- On every completed root run, an unfinished run is skipped when the setting is
-- on; otherwise the example is looked up, every evaluator is applied inline in
-- order, the results are logged under the @(run, example)@ pair and handed to the
-- sink.
newEvaluatorTracer :: EvaluationSettings -> [RunEvaluator] -> IO EvaluatorTracer
newEvaluatorTracer settings evaluators = do
  logRef <- newIORef []
  let persist run = unless (evaluationSkipUnfinished settings && unfinished run) $ do
        example <- case runReferenceExampleId run of
          Nothing -> pure Nothing
          Just exampleId -> evaluationLookupExample settings exampleId
        results <- forM evaluators (\evaluator -> evaluator run example)
        let allResults = concat results
        modifyIORef' logRef (((runId run, runReferenceExampleId run), allResults) :)
        evaluationSink settings run allResults
  tracer <- newTracer "evaluator" (defaultTracerHooks persist)
  pure (EvaluatorTracer tracer logRef)

-- | The @(run, example)@ log of a tracer, in evaluation order.
evaluationLog :: EvaluatorTracer -> IO [((RunId, Maybe UUID), [EvaluationResult])]
evaluationLog = fmap reverse . readIORef . evaluatorLog

-- | A run with no outputs or an empty output object.
unfinished :: Run -> Bool
unfinished run = case runOutputs run of
  Nothing -> True
  Just (Object o) -> KeyMap.null o
  Just _ -> False
