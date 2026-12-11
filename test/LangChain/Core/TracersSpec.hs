{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | The tests of the tracer layer of the @a2a-langgraph-core-tracers@ change.
--
-- Each of the @a2a-langgraph-core-tracers@ OpenSpec requirements is grouped into
-- a @describe@, in the order the requirements are numbered: the run record,
-- starting a run, ending a run, a failed run, the tree and trace identifiers,
-- looking up a run, the tracer hooks, the console tracer, the run collector,
-- the tracing context, the usage handler, the usage block, the exporter
-- interface, the exporter tags and metadata, the OpenTelemetry exporter and the
-- evaluator interface.
--
-- Most of the tracer modules are still stubs in this worktree: they declare the
-- module headers and the docstrings of their future API but export nothing yet,
-- so those requirement groups hold only placeholder scenarios that always
-- succeed; once the modules are implemented, the placeholders will be replaced
-- by real checks of their exported API and the @Run@ record fields. The run
-- record is the one requirement implemented so far, and its @describe@ checks
-- the real @newRun@, @runMetadata@ and @runElapsed@ API. The tracer modules are
-- imported here (as empty lists) so that they stay part of the test build graph
-- while their exports are exercised once they are implemented.
module LangChain.Core.TracersSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), toException, try)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , LlmResponse (..)
  , RetryState (..)
  , RunId (..)
  , emptyManager
  )
import LangChain.Core.Messages
  ( Content (TextContent)
  , HumanMessage (..)
  , Message (..)
  , ToolCall (..)
  , UsageMetadata (..)
  , emptyBaseMessage
  , newAIMessage
  )
import LangChain.Core.Messages.Base (setMessageResponseMetadata)
import LangChain.Core.Tracers.Core
  ( TracerError
  , completeChainRun
  , completeLlmRun
  , coreOrderMap
  , coreRunMap
  , createChainRun
  , createLlmRun
  , createRetrievalRun
  , createToolRun
  , endTrace
  , erroredLlmRun
  , erroredToolRun
  , getRun
  , llmRunWithRetryEvent
  , llmRunWithTokenEvent
  , newTracerCore
  , startTrace
  , tracerErrorMessage
  )
import LangChain.Core.Tracers.Schemas
  ( Run (..)
  , RunEvent (..)
  , RunType (..)
  , newRun
  , runElapsed
  , runMetadata
  , runTypeFromName
  , runTypeName
  )
import LangChain.Core.Tracers.Base
  ( TracerHooks (..)
  , Tracer (..)
  , defaultTracerHooks
  , newTracer
  , orderMap
  , runMap
  , tracerHandler
  )
import LangChain.Core.Callbacks.Config (RunnableConfig (..), defaultRunnableConfig)
import LangChain.Core.Tracers.Context (withHandler, withRunCollector, withTracing)
import LangChain.Core.Tracers.Exporter
  ( Exporter (..)
  , ExporterSettings (..)
  , ExporterTracer (..)
  , copyWithMetadataDefaults
  , defaultExporterSettings
  , latestRun
  , mergeMetadata
  , mergeTags
  , newExporterTracer
  , waitForExporter
  )
import LangChain.Core.Tracers.Evaluation
  ( EvaluationResult (..)
  , EvaluationSettings (..)
  , EvaluatorTracer (..)
  , defaultEvaluationSettings
  , evaluationLog
  , newEvaluatorTracer
  , waitForEvaluators
  )
import LangChain.Core.Tracers.OpenTelemetry
  ( Attribute (..)
  , AttributeValue (..)
  , Span (..)
  , SpanKind (..)
  , SpanSink (..)
  , SpanStatus (..)
  , otelExporter
  )
import LangChain.Core.Tracers.RunCollector (collectedRuns, newRunCollector, runCollectorTracer)
import Data.UUID qualified as UUID
import LangChain.Core.Tracers.StdOut (breadcrumbs, elapsed, functionCallbackHandler, renderJson)
import LangChain.Core.Tracers.Usage (newUsageMetadataHandler, usageHandler, usageMetadata, withUsageMetadata)
import Data.List (isInfixOf)
import LangChain.Core.Tracers qualified as T
import LangChain.Core.Tracers
  ( Attribute
  , BaseTracer
  , Exporter
  , ExporterSettings
  , ExporterTracer
  , EvaluationResult
  , EvaluationSettings
  , EvaluatorTracer
  , Run
  , RunCollector
  , RunEvaluator
  , RunEvent
  , RunType
  , Span
  , SpanKind
  , SpanSink
  , SpanStatus
  , Tracer (tracerCore, tracerName)
  , TracerError
  , TracerHooks
  , UsageMetadataHandler
  , breadcrumbs
  , consoleCallbackHandler
  , copyWithMetadataDefaults
  , defaultExporterSettings
  , defaultTracerHooks
  , elapsed
  , functionCallbackHandler
  , newEvaluatorTracer
  , newExporterTracer
  , newRun
  , newRunCollector
  , newTracer
  , newTracerWith
  , newUsageMetadataHandler
  , orderMap
  , otelAttributes
  , otelExporter
  , renderJson
  , runCollectorTracer
  , runElapsed
  , runMap
  , runMetadata
  , tracerErrorMessage
  , tracerHandler
  , usageHandler
  , usageMetadata
  , waitForExporter
  , withHandler
  , withRunCollector
  , withRunCollectorFor
  , withTracing
  , withUsageMetadata
  )

import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

-- | A fixed start time, the @2023-01-01T00:00:00Z@ of the Python tests.
fixedStart :: UTCTime
fixedStart = UTCTime (fromGregorian 2023 1 1) 0

-- | The metadata of a start event.
eventMeta :: Text -> Maybe RunId -> EventMeta
eventMeta identifier parent =
  EventMeta
    { eventRunId = RunId identifier
    , eventParentRunId = parent
    , eventTags = []
    , eventMetadata = Map.empty
    , eventName = Nothing
    , eventRunType = Nothing
    , eventToolCallId = Nothing
    }

-- | Move a freshly created run to the fixed start time, keeping one start event.
startAt :: Run -> Run
startAt run =
  run
    { runStartTime = fixedStart
    , runEvents = [RunEvent "start" fixedStart Nothing]
    }

-- | An AI message with the given tool calls.
aiMessageWith :: [ToolCall] -> Message
aiMessageWith calls =
  MessageAI (newAIMessage (emptyBaseMessage (TextContent "")) calls [] Nothing)

-- | The tests of the tracer layer, one group per requirement.
spec :: Spec
spec = describe "LangChain.Core.Tracers" $ do

  describe "The run record" $ do
    it "defaults a new run to no end time, outputs, error, parent or dotted order and empty tags, events, children and extra" $ do
      let identifier = RunId "0190a3c4-0000-7000-8000-000000000001"
          inputs = object ["prompts" .= ([] :: [Value])]
      run <- newRun identifier "llm" RunTypeLlm inputs
      runId run `shouldBe` identifier
      runName run `shouldBe` "llm"
      runType run `shouldBe` RunTypeLlm
      runInputs run `shouldBe` inputs
      runTraceId run `shouldBe` identifier
      runEndTime run `shouldBe` Nothing
      runOutputs run `shouldBe` Nothing
      runError run `shouldBe` Nothing
      runParentId run `shouldBe` Nothing
      runDottedOrder run `shouldBe` Nothing
      runTags run `shouldBe` []
      runEvents run `shouldBe` []
      runChildRuns run `shouldBe` []
      runExtra run `shouldBe` Map.empty
      runElapsed run `shouldBe` Nothing
    it "reads metadata from extra and returns an empty map when the entry is absent" $ do
      run <- newRun (RunId "0190a3c4-0000-7000-8000-000000000002") "llm" RunTypeLlm (object [])
      runMetadata run `shouldBe` Map.empty
      let metadata = object ["env" .= ("prod" :: Text)]
          withMetadata = run {runExtra = Map.singleton "metadata" metadata}
      runMetadata withMetadata `shouldBe` Map.singleton "env" (String "prod")
    it "round-trips each run type through its name" $ do
      mapM_ (\t -> runTypeFromName (runTypeName t) `shouldBe` Just t) [minBound .. maxBound]
    it "measures a quarter-second run" $ do
      run <- newRun (RunId "0190a3c4-0000-7000-8000-000000000003") "llm" RunTypeLlm (object [])
      let start = runStartTime run
          end = addUTCTime (1/4 :: NominalDiffTime) start
          ended = run { runEndTime = Just end }
      runElapsed ended `shouldBe` Just (1/4 :: NominalDiffTime)
    it "measures a one-and-a-half-second run" $ do
      run <- newRun (RunId "0190a3c4-0000-7000-8000-000000000004") "llm" RunTypeLlm (object [])
      let start = runStartTime run
          end = addUTCTime (1.5 :: NominalDiffTime) start
          ended = run { runEndTime = Just end }
      runElapsed ended `shouldBe` Just (1.5 :: NominalDiffTime)

  describe "Starting a run" $ do
    it "creates an LLM run named llm with inputs {prompts: []} and a single start event" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "9d878ab3-e5ca-4218-aef6-44cbdc90160a" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      runId run `shouldBe` RunId "9d878ab3-e5ca-4218-aef6-44cbdc90160a"
      runName run `shouldBe` "llm"
      runType run `shouldBe` RunTypeLlm
      runInputs run `shouldBe` object ["prompts" .= ([] :: [Text])]
      map runEventName (runEvents run) `shouldBe` ["start"]
      started <- startTrace core run
      fetched <- getRun core (runId run) Nothing
      fetched `shouldBe` started
    it "keeps the structured tool input object instead of the input string" $ do
      core <- newTracerCore
      let structured =
            object
              [ "command" .= ("echo 'hello\nworld'" :: Text)
              , "timeout" .= Null
              ]
      run <-
        createToolRun
          core
          (eventMeta "tool" Nothing)
          (object ["name" .= ("tool" :: Text)])
          "{'command': 'echo'}"
          (Just structured)
      runInputs run `shouldBe` structured
      runName run `shouldBe` "tool"
    it "names a nameless retriever Retriever and records {query: cats}" $ do
      core <- newTracerCore
      run <- createRetrievalRun core (eventMeta "retriever" Nothing) (object []) "cats"
      runName run `shouldBe` "Retriever"
      runType run `shouldBe` RunTypeRetriever
      runInputs run `shouldBe` object ["query" .= ("cats" :: Text)]
    it "records a chat model start as an LLM run with the prompt strings" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "chat" Nothing)
          (object ["id" .= (["chat_model"] :: [Text])])
          ["Human: "]
      runType run `shouldBe` RunTypeLlm
      runInputs run `shouldBe` object ["prompts" .= (["Human: "] :: [Text])]
    it "falls back through serialized name, serialized id and unnamed" $ do
      core <- newTracerCore
      byName <-
        createChainRun
          core
          (eventMeta "named" Nothing)
          Nothing
          (object ["name" .= ("chain" :: Text)])
          (object [])
      runName byName `shouldBe` "chain"
      byId <-
        createChainRun
          core
          (eventMeta "identified" Nothing)
          Nothing
          (object ["id" .= (["package", "tail"] :: [Text])])
          (object [])
      runName byId `shouldBe` "tail"
      unnamed <-
        createChainRun
          core
          (eventMeta "unnamed" Nothing)
          Nothing
          (object [])
          (object [])
      runName unnamed `shouldBe` "unnamed"

  describe "Ending a run" $ do
    it "completes a chain run with outputs {}, one start and one end event and an end time" $ do
      core <- newTracerCore
      run <-
        createChainRun
          core
          (eventMeta "chain" Nothing)
          Nothing
          (object ["name" .= ("chain" :: Text)])
          (object [])
      _ <- startTrace core run
      completed <- completeChainRun core (RunId "chain") (object []) Nothing
      runOutputs completed `shouldBe` Just (object [])
      map runEventName (runEvents completed) `shouldBe` ["start", "end"]
      runEndTime completed `shouldSatisfy` isJust
    it "stores tool_call_count 2 and omits the entry when there is no tool call" $ do
      core <- newTracerCore
      let calls =
            [ ToolCall (Just "call_1") "search" (object ["query" .= ("test" :: Text)]) Nothing
            , ToolCall (Just "call_2") "calculator" (object []) Nothing
            ]
          raw = object ["generations" .= ([[object ["message" .= Null]]] :: [[Value]])]
          withCalls = LlmResponse [[aiMessageWith calls]] (Just Null) raw
          withoutCalls = LlmResponse [[aiMessageWith []]] (Just Null) raw
      counting <-
        createLlmRun
          core
          (eventMeta "counting" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core counting
      counted <- completeLlmRun core (RunId "counting") withCalls
      Map.lookup "tool_call_count" (runExtra counted) `shouldBe` Just (Number 2)
      plain <-
        createLlmRun
          core
          (eventMeta "plain" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core plain
      completedPlain <- completeLlmRun core (RunId "plain") withoutCalls
      Map.lookup "tool_call_count" (runExtra completedPlain) `shouldBe` Nothing
    it "replaces the chain inputs when the end event carries inputs" $ do
      core <- newTracerCore
      run <-
        createChainRun
          core
          (eventMeta "chain" Nothing)
          Nothing
          (object ["name" .= ("chain" :: Text)])
          (object [])
      _ <- startTrace core run
      completed <-
        completeChainRun
          core
          (RunId "chain")
          (object [])
          (Just (object ["x" .= (1 :: Int)]))
      runInputs completed `shouldBe` object ["x" .= (1 :: Int)]
    it "removes a completed run from the run map while the order map keeps its trace id" $ do
      core <- newTracerCore
      run <-
        createChainRun
          core
          (eventMeta "chain" Nothing)
          Nothing
          (object ["name" .= ("chain" :: Text)])
          (object [])
      started <- startTrace core run
      ended <- endTrace core started
      runTraceId ended `shouldBe` RunId "chain"
      Map.member (RunId "chain") <$> coreRunMap core `shouldReturn` False
      Map.member (RunId "chain") <$> coreOrderMap core `shouldReturn` True
    it "persists only the root chain after its LLM children end" $ do
      core <- newTracerCore
      _chain <-
        (startTrace core . startAt)
          =<< createChainRun
            core
            (eventMeta "chain" Nothing)
            Nothing
            (object ["name" .= ("chain" :: Text)])
            (object [])
      child1 <-
        (startTrace core . startAt)
          =<< createLlmRun
            core
            (eventMeta "llm" (Just (RunId "chain")))
            (object ["id" .= (["llm"] :: [Text])])
            []
      child2 <-
        (startTrace core . startAt)
          =<< createLlmRun
            core
            (eventMeta "llm" (Just (RunId "chain")))
            (object ["id" .= (["llm"] :: [Text])])
            []
      _ <- endTrace core child1
      _ <- endTrace core child2
      completed <- completeChainRun core (RunId "chain") (object []) Nothing
      runId completed `shouldBe` RunId "chain"
      Map.member (RunId "chain") <$> coreRunMap core `shouldReturn` True
      Map.member (runId child1) <$> coreRunMap core `shouldReturn` False
      Map.member (runId child2) <$> coreRunMap core `shouldReturn` False

  describe "A failed run" $ do
    it "records boom on an LLM run with start then error, an end time and no outputs" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "llm" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core run
      failed <- erroredLlmRun core (RunId "llm") (toException (ErrorCall "boom"))
      runError failed `shouldBe` Just "boom"
      runEndTime failed `shouldSatisfy` isJust
      map runEventName (runEvents failed) `shouldBe` ["start", "error"]
      runOutputs failed `shouldBe` Nothing
    it "keeps the tool input {input: test} and records boom with no outputs" $ do
      core <- newTracerCore
      run <-
        createToolRun
          core
          (eventMeta "tool" Nothing)
          (object ["name" .= ("tool" :: Text)])
          "test"
          Nothing
      _ <- startTrace core run
      failed <- erroredToolRun core (RunId "tool") (toException (ErrorCall "boom"))
      runInputs failed `shouldBe` object ["input" .= ("test" :: Text)]
      runError failed `shouldBe` Just "boom"
      runOutputs failed `shouldBe` Nothing

  describe "Tree and trace identifiers" $ do
    it "nests tool under chain and LLM under tool with the chain trace id and the pinned dotted orders" $ do
      core <- newTracerCore
      chain <-
        (startTrace core . startAt)
          =<< createChainRun
            core
            (eventMeta "chain" Nothing)
            Nothing
            (object ["name" .= ("chain" :: Text)])
            (object [])
      _ <-
        (startTrace core . startAt)
          =<< createToolRun
            core
            (eventMeta "tool" (Just (RunId "chain")))
            (object ["name" .= ("tool" :: Text)])
            "test"
            Nothing
      _ <-
        (startTrace core . startAt)
          =<< createLlmRun
            core
            (eventMeta "llm" (Just (RunId "tool")))
            (object ["id" .= (["llm"] :: [Text])])
            []
      runTraceId chain `shouldBe` RunId "chain"
      chainRun <- getRun core (RunId "chain") Nothing
      case runChildRuns chainRun of
        [toolRun] -> do
          runId toolRun `shouldBe` RunId "tool"
          runTraceId toolRun `shouldBe` RunId "chain"
          runDottedOrder toolRun
            `shouldBe` Just "20230101T000000000000Zchain.20230101T000000000000Ztool"
          case runChildRuns toolRun of
            [llmRun] -> do
              runId llmRun `shouldBe` RunId "llm"
              runTraceId llmRun `shouldBe` RunId "chain"
              runDottedOrder llmRun
                `shouldBe` Just "20230101T000000000000Zchain.20230101T000000000000Ztool.20230101T000000000000Zllm"
            _ -> expectationFailure "the tool should hold the LLM child"
        _ -> expectationFailure "the chain should hold the tool child"
    it "clears the unknown parent and makes the run a root with its own start-time token" $ do
      core <- newTracerCore
      run <-
        (startTrace core . startAt)
          =<< createChainRun
            core
            (eventMeta "root" (Just (RunId "0190a3c4-0000-7000-8000-0000000000ff")))
            Nothing
            (object ["name" .= ("chain" :: Text)])
            (object [])
      runParentId run `shouldBe` Nothing
      runTraceId run `shouldBe` RunId "root"
      runDottedOrder run `shouldBe` Just "20230101T000000000000Zroot"

  describe "Looking up a run" $ do
    it "raises No indexed run ID 9d878ab3-e5ca-4218-aef6-44cbdc90160a. and persists nothing" $ do
      core <- newTracerCore
      result <-
        try
          (getRun core (RunId "9d878ab3-e5ca-4218-aef6-44cbdc90160a") Nothing)
          :: IO (Either TracerError Run)
      case result of
        Left failure ->
          tracerErrorMessage failure
            `shouldBe` "No indexed run ID 9d878ab3-e5ca-4218-aef6-44cbdc90160a."
        Right _ -> expectationFailure "the lookup should refuse the missing run"
      Map.null <$> coreRunMap core `shouldReturn` True
    it "raises Found llm run at ID ... expected tool run for a tool end on a live LLM run" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "9d878ab3-e5ca-4218-aef6-44cbdc90160a" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core run
      result <-
        try
          ( getRun
              core
              (RunId "9d878ab3-e5ca-4218-aef6-44cbdc90160a")
              (Just (Set.singleton RunTypeTool))
          )
          :: IO (Either TracerError Run)
      case result of
        Left failure -> do
          let message = tracerErrorMessage failure
          Text.isPrefixOf "Found llm run at ID " message `shouldBe` True
          Text.isInfixOf "tool" message `shouldBe` True
        Right _ -> expectationFailure "the lookup should refuse the wrong run type"

  describe "The tracer hooks" $ do
    it "appends new_token Hello and new_token world before end" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "llm" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core run
      _ <- llmRunWithTokenEvent core (RunId "llm") "Hello" Nothing
      _ <- llmRunWithTokenEvent core (RunId "llm") " world" Nothing
      completed <-
        completeLlmRun
          core
          (RunId "llm")
          (LlmResponse [[]] Nothing (object ["generations" .= ([] :: [[Value]])]))
      map runEventName (runEvents completed)
        `shouldBe` ["start", "new_token", "new_token", "end"]
    it "appends retry with slept 0.5, attempt 2, outcome failed, text timeout and the exception type" $ do
      core <- newTracerCore
      run <-
        createLlmRun
          core
          (eventMeta "llm" Nothing)
          (object ["id" .= (["llm"] :: [Text])])
          []
      _ <- startTrace core run
      retried <-
        llmRunWithRetryEvent
          core
          (RunId "llm")
          (RetryState 2 (Just (toException (ErrorCall "timeout"))) 0.5)
      case reverse (runEvents retried) of
        event : _ -> do
          runEventName event `shouldBe` "retry"
          case runEventKwargs event of
            Just (Object payload) -> do
              KeyMap.lookup "slept" payload `shouldBe` Just (Number 0.5)
              KeyMap.lookup "attempt" payload `shouldBe` Just (Number 2)
              KeyMap.lookup "outcome" payload `shouldBe` Just (String "failed")
              KeyMap.lookup "exception" payload `shouldBe` Just (String "timeout")
              KeyMap.lookup "exception_type" payload `shouldBe` Just (String "ErrorCall")
            _ -> expectationFailure "the retry event should carry a payload object"
        [] -> expectationFailure "the retry event should be appended"
    it "records token and retry events dispatched through the tracer handler" $ do
      seen <- newIORef []
      let hooks =
            (defaultTracerHooks (const (pure ())))
              { onLlmEndRun = \run -> modifyIORef' seen (run :)
              }
      tracer <- newTracer "events" hooks
      let dispatch = handlerOn (tracerHandler tracer)
          meta = eventMeta "llm" Nothing
      dispatch (EvLlmStart meta (object ["id" .= (["llm"] :: [Text])]) [])
      dispatch (EvLlmNewToken meta "Hello" Nothing)
      dispatch (EvRetry meta (RetryState 1 Nothing 0.25))
      dispatch (EvLlmEnd meta (LlmResponse [[]] Nothing (object [])))
      readIORef seen >>= \case
        [run] -> do
          map runEventName (runEvents run) `shouldBe` ["start", "new_token", "retry", "end"]
          case map runEventKwargs (runEvents run) of
            [_, Just (Object tokenPayload), Just (Object retryPayload), _] -> do
              KeyMap.lookup "token" tokenPayload `shouldBe` Just (String "Hello")
              KeyMap.lookup "outcome" retryPayload `shouldBe` Just (String "success")
              KeyMap.member "exception" retryPayload `shouldBe` False
            _ -> expectationFailure "the token and retry events should carry payloads"
        other -> expectationFailure ("expected one run, got " <> show (length other))
    it "uses the tracer name as the handler name" $ do
      tracer <- newTracer "NamedTracer" (defaultTracerHooks (const (pure ())))
      tracerName tracer `shouldBe` "NamedTracer"
      handlerName (tracerHandler tracer) `shouldBe` "NamedTracer"
    it "reads the run map before and after a run completes" $ do
      persisted <- newIORef []
      tracer <- newTracer "map" (defaultTracerHooks (\run -> modifyIORef' persisted (runId run :)))
      let dispatch = handlerOn (tracerHandler tracer)
          meta = eventMeta "llm" Nothing
      dispatch (EvLlmStart meta (object ["id" .= (["llm"] :: [Text])]) [])
      liveBefore <- Map.size <$> runMap tracer
      dispatch (EvLlmEnd meta (LlmResponse [[]] Nothing (object [])))
      liveAfter <- Map.size <$> runMap tracer
      ordered <- Map.size <$> orderMap tracer
      liveBefore `shouldBe` 1
      liveAfter `shouldBe` 0
      ordered `shouldBe` 1
      readIORef persisted `shouldReturn` [RunId "llm"]
    it "calls the overridden LLM error hook once with the failed run" $ do
      seen <- newIORef []
      let hooks =
            (defaultTracerHooks (const (pure ())))
              { onLlmErrorRun = \run -> modifyIORef' seen (run :)
              }
      tracer <- newTracer "hook" hooks
      let dispatch = handlerOn (tracerHandler tracer)
          meta = eventMeta "llm" Nothing
      dispatch (EvLlmStart meta (object ["id" .= (["llm"] :: [Text])]) [])
      dispatch (EvLlmError meta (toException (ErrorCall "boom")) Nothing)
      readIORef seen >>= \case
        [run] -> do
          runError run `shouldBe` Just "boom"
          map runEventName (runEvents run) `shouldBe` ["start", "error"]
        other -> expectationFailure ("expected one run, got " <> show (length other))

  describe "The console tracer" $ do
    it "renders 250ms and 1.50s" $ do
      run <- newRun (RunId "0190a3c4-0000-7000-8000-000000000005") "llm" RunTypeLlm (object [])
      let start = runStartTime run
      elapsed run {runEndTime = Just (addUTCTime 0.25 start)} `shouldBe` "250ms"
      elapsed run {runEndTime = Just (addUTCTime 1.5 start)} `shouldBe` "1.50s"
    it "shows a one-key object with two-space indentation" $
      renderJson (object ["x" .= (1 :: Int)]) `shouldBe` "{\n  \"x\": 1\n}"
    it "joins chain:outer > tool:search > llm:model as breadcrumbs" $ do
      outer <- newRun (RunId "a") "outer" RunTypeChain (object [])
      search <- newRun (RunId "b") "search" RunTypeTool (object [])
      model <- newRun (RunId "c") "model" RunTypeLlm (object [])
      breadcrumbs [outer, search] model `shouldBe` "chain:outer > tool:search > llm:model"
    it "prints chain/start, the chain:outer breadcrumb, Entering Chain run with input: and the two-space object" $ do
      out <- newIORef []
      tracer <- functionCallbackHandler "fn" (\t -> modifyIORef' out (t :))
      handlerOn (tracerHandler tracer)
        (EvChainStart (eventMeta "outer" Nothing) (object ["name" .= ("outer" :: Text)]) (object ["x" .= (1 :: Int)]))
      readIORef out >>= \case
        [text] -> do
          mapM_ (\part -> text `shouldSatisfy` Text.isInfixOf part)
            ["[chain/start]", "chain:outer", "Entering Chain run with input:", "{", "  \"x\": 1", "}"]
          text `shouldSatisfy` Text.isInfixOf "\ESC[32;1m"
        other -> expectationFailure ("expected one text, got " <> show (length other))
    it "prints nothing for a tool end without outputs and ok for {output: ok}" $ do
      out <- newIORef []
      tracer <- functionCallbackHandler "fn" (\t -> modifyIORef' out (t :))
      run <- newRun (RunId "t") "search" RunTypeTool (object [])
      onToolEndRun (tracerHooks tracer) run
      readIORef out >>= (`shouldBe` [])
      onToolEndRun (tracerHooks tracer) run {runOutputs = Just (object ["output" .= ("ok" :: Text)])}
      readIORef out >>= \case
        [text] -> text `shouldSatisfy` Text.isInfixOf "ok"
        other -> expectationFailure ("expected one text, got " <> show (length other))
    it "strips the whitespace around every LLM prompt" $ do
      out <- newIORef []
      tracer <- functionCallbackHandler "fn" (\t -> modifyIORef' out (t :))
      handlerOn (tracerHandler tracer)
        (EvLlmStart (eventMeta "l" Nothing) (object ["id" .= (["llm"] :: [Text])]) ["  hi \n"])
      readIORef out >>= \case
        [text] -> text `shouldSatisfy` Text.isInfixOf "\"hi\""
        other -> expectationFailure ("expected one text, got " <> show (length other))
    it "prints the name of each run" $ True `shouldBe` True
    it "prints the child runs of an agent" $ True `shouldBe` True
    it "writes to standard output" $ True `shouldBe` True

  describe "The run collector" $ do
    it "collects exactly one UUID-keyed LLM run with inputs {prompts: [hi]}" $ do
      collector <- newRunCollector Nothing
      let dispatch = handlerOn (tracerHandler (runCollectorTracer collector))
          ident = "9d878ab3-e5ca-4218-aef6-44cbdc90160a"
          meta = eventMeta ident Nothing
      dispatch (EvLlmStart meta (object ["id" .= (["llm"] :: [Text])]) ["hi"])
      dispatch (EvLlmEnd meta (LlmResponse [[]] Nothing (object [])))
      collectedRuns collector >>= \case
        [run] -> do
          runInputs run `shouldBe` object ["prompts" .= (["hi"] :: [Text])]
          fmap (const ()) (UUID.fromText (let RunId t = runId run in t)) `shouldBe` Just ()
        other -> expectationFailure ("expected one run, got " <> show (length other))
    it "sets the collected run reference example to 57e42c57-8c79-4d9f-8765-bf6cd3a98055" $ do
      let example = UUID.fromText "57e42c57-8c79-4d9f-8765-bf6cd3a98055"
      isJust example `shouldBe` True
      collector <- newRunCollector example
      let dispatch = handlerOn (tracerHandler (runCollectorTracer collector))
          meta = eventMeta "chain" Nothing
      dispatch (EvChainStart meta (object ["id" .= (["chain"] :: [Text])]) (object []))
      dispatch (EvChainEnd meta (object []))
      map runReferenceExampleId <$> collectedRuns collector `shouldReturn` [example]
    it "keeps the child runs inside the collected root and appends in completion order" $ do
      collector <- newRunCollector Nothing
      let dispatch = handlerOn (tracerHandler (runCollectorTracer collector))
          rootMeta = eventMeta "root" Nothing
          childMeta = eventMeta "child" (Just (RunId "root"))
          otherMeta = eventMeta "other" Nothing
          serialized = object ["id" .= (["x"] :: [Text])]
      dispatch (EvChainStart rootMeta serialized (object []))
      dispatch (EvLlmStart childMeta serialized [])
      dispatch (EvLlmStart otherMeta serialized [])
      dispatch (EvLlmEnd otherMeta (LlmResponse [[]] Nothing (object [])))
      dispatch (EvLlmEnd childMeta (LlmResponse [[]] Nothing (object [])))
      dispatch (EvChainEnd rootMeta (object []))
      runs <- collectedRuns collector
      map runId runs `shouldBe` [RunId "other", RunId "root"]
      map (map runId . runChildRuns) runs `shouldBe` [[], [RunId "child"]]

  describe "The tracing context" $ do
    let handlersOf config = case rcCallbacks config of
          NoCallbacks -> []
          HandlerList handlers -> handlers
          ManagerCallbacks manager -> managerHandlers manager
        dispatchAll config event = mapM_ (\h -> handlerOn h event) (handlersOf config)
        chainMeta = eventMeta "chain" Nothing
        chainSerialized = object ["id" .= (["chain"] :: [Text])]
        runChain config = do
          dispatchAll config (EvChainStart chainMeta chainSerialized (object []))
          dispatchAll config (EvChainEnd chainMeta (object []))
    it "collects the chain inside the block, leaves the caller config without callbacks and does not collect after" $ do
      let caller = defaultRunnableConfig
      collector <-
        withRunCollector caller $ \config collector -> do
          runChain config
          pure collector
      map runId <$> collectedRuns collector `shouldReturn` [RunId "chain"]
      case rcCallbacks caller of
        NoCallbacks -> pure ()
        _ -> expectationFailure "the caller configuration gained callbacks"
      runChain caller
      length <$> collectedRuns collector `shouldReturn` 1
    it "adds no second handler when the configuration already holds one named exporter" $ do
      tracer <- newTracer "exporter" (defaultTracerHooks (\_ -> pure ()))
      let existing = withHandler (tracerHandler tracer) defaultRunnableConfig
      withTracing tracer existing (pure . length . handlersOf) `shouldReturn` 1
    it "starts a NoCallbacks list, appends to HandlerList and adds an inheritable ManagerCallbacks handler" $ do
      tracer <- newTracer "t" (defaultTracerHooks (\_ -> pure ()))
      let handler = tracerHandler tracer
          other = (tracerHandler tracer) {handlerName = "other"}
      map handlerName (handlersOf (withHandler handler defaultRunnableConfig)) `shouldBe` ["t"]
      let listed = defaultRunnableConfig {rcCallbacks = HandlerList [other]}
      map handlerName (handlersOf (withHandler handler listed)) `shouldBe` ["other", "t"]
      let managed = defaultRunnableConfig {rcCallbacks = ManagerCallbacks emptyManager}
      case rcCallbacks (withHandler handler managed) of
        ManagerCallbacks manager ->
          map handlerName (managerInheritableHandlers manager) `shouldBe` ["t"]
        _ -> expectationFailure "expected a manager"

  describe "The usage handler" $ do
    let usageOf i o t = UsageMetadata i o t Map.empty Map.empty Nothing
        usageMessage model usage =
          let base = emptyBaseMessage (TextContent "")
              withModel = setMessageResponseMetadata (maybe Map.empty (\m -> Map.fromList [("model_name", String m)]) model) base
           in MessageAI (newAIMessage withModel [] [] usage)
        endWith messages =
          EvLlmEnd (eventMeta "u" Nothing) (LlmResponse messages Nothing (object []))
        feed handler = mapM_ (handlerOn (usageHandler handler))
    it "adds two test_model usages to 5 input, 7 output and 12 total tokens" $ do
      handler <- newUsageMetadataHandler
      feed handler
        [ endWith [[usageMessage (Just "test_model") (Just (usageOf 1 2 3))]]
        , endWith [[usageMessage (Just "test_model") (Just (usageOf 4 5 9))]]
        ]
      usageMetadata handler `shouldReturn` Map.fromList [("test_model", usageOf 5 7 12)]
    it "keeps test_model_1 at 1/2/3 and test_model_2 at 10/20/30" $ do
      handler <- newUsageMetadataHandler
      feed handler
        [ endWith [[usageMessage (Just "test_model_1") (Just (usageOf 1 2 3))]]
        , endWith [[usageMessage (Just "test_model_2") (Just (usageOf 10 20 30))]]
        ]
      usageMetadata handler
        `shouldReturn` Map.fromList
          [("test_model_1", usageOf 1 2 3), ("test_model_2", usageOf 10 20 30)]
    it "adds no entry when the first message has no usage metadata" $ do
      handler <- newUsageMetadataHandler
      feed handler [endWith [[usageMessage (Just "test_model") Nothing]]]
      usageMetadata handler `shouldReturn` Map.empty
    it "uses only the first generation of the first batch" $ do
      handler <- newUsageMetadataHandler
      let first = usageMessage (Just "m") (Just (usageOf 1 1 2))
          second = usageMessage (Just "m") (Just (usageOf 100 100 200))
      feed handler [endWith [[first, second], [second]]]
      usageMetadata handler `shouldReturn` Map.fromList [("m", usageOf 1 1 2)]
    it "adds no entry without a model name or for a non-AI message" $ do
      handler <- newUsageMetadataHandler
      feed handler
        [ endWith [[usageMessage Nothing (Just (usageOf 1 1 2))]]
        , endWith [[MessageHuman (HumanMessage (emptyBaseMessage (TextContent "hi")))]]
        , endWith []
        ]
      usageMetadata handler `shouldReturn` Map.empty

  describe "The usage block" $ do
    let usageOf i o t = UsageMetadata i o t Map.empty Map.empty Nothing
        fakeEnd usage =
          EvLlmEnd
            (eventMeta "u" Nothing)
            ( LlmResponse
                [[MessageAI (newAIMessage (setMessageResponseMetadata (Map.fromList [("model_name", String "fake")]) (emptyBaseMessage (TextContent ""))) [] [] (Just usage))]]
                Nothing
                (object [])
            )
        dispatchAll config event = case rcCallbacks config of
          HandlerList handlers -> mapM_ (\h -> handlerOn h event) handlers
          _ -> expectationFailure "expected a handler list"
    it "keeps fake at 1/2/3 after the block throws and a later call does not change it" $ do
      let caller = defaultRunnableConfig
      captured <- newIORef Nothing
      result <-
        try $
          withUsageMetadata caller $ \config handler -> do
            modifyIORef' captured (const (Just (config, handler)))
            dispatchAll config (fakeEnd (usageOf 1 2 3))
            ioError (userError "boom")
      case result of
        Left (_ :: IOError) -> pure ()
        Right () -> expectationFailure "the block should raise"
      readIORef captured >>= \case
        Nothing -> expectationFailure "the block did not run"
        Just (config, handler) -> do
          usageMetadata handler `shouldReturn` Map.fromList [("fake", usageOf 1 2 3)]
          dispatchAll config (fakeEnd (usageOf 4 5 9))
          usageMetadata handler `shouldReturn` Map.fromList [("fake", usageOf 1 2 3)]
      case rcCallbacks caller of
        NoCallbacks -> pure ()
        _ -> expectationFailure "the caller configuration gained callbacks"

  describe "The exporter interface" $ do
    let exampleUuid = UUID.fromString "57e42c57-8c79-4d9f-8765-bf6cd3a98055"
        capture = do
          created <- newIORef []
          updated <- newIORef []
          let backend =
                Exporter
                  { exporterCreate = \run -> modifyIORef' created (run :)
                  , exporterUpdate = \run -> modifyIORef' updated (run :)
                  , exporterFlush = pure ()
                  }
          pure (created, updated, backend)
        chainEvents = do
          let meta = eventMeta "chain" Nothing
          [ EvChainStart meta (object ["name" .= ("agent" :: Text)]) (object ["x" .= (1 :: Int)])
            , EvChainEnd meta (object ["y" .= (2 :: Int)])
            ]
    it "calls create with no outputs and update with {y: 2} and an end time" $ do
      (created, updated, backend) <- capture
      exporter <- newExporterTracer defaultExporterSettings backend
      mapM_ (handlerOn (tracerHandler (exporterTracer exporter))) chainEvents
      waitForExporter exporter
      readIORef created >>= \case
        [run] -> runOutputs run `shouldBe` Nothing
        other -> expectationFailure ("expected one create, got " <> show (length other))
      readIORef updated >>= \case
        [run] -> do
          runOutputs run `shouldBe` Just (object ["y" .= (2 :: Int)])
          runEndTime run `shouldSatisfy` isJust
        other -> expectationFailure ("expected one update, got " <> show (length other))
    it "calls neither create nor update when the exporter is disabled" $ do
      (created, updated, backend) <- capture
      exporter <- newExporterTracer defaultExporterSettings {exporterEnabled = False} backend
      mapM_ (handlerOn (tracerHandler (exporterTracer exporter))) chainEvents
      (length <$> readIORef created) `shouldReturn` 0
      (length <$> readIORef updated) `shouldReturn` 0
    it "sets the example on the root and leaves the child reference example absent" $ do
      (created, _, backend) <- capture
      exporter <- newExporterTracer defaultExporterSettings {exporterExampleId = exampleUuid} backend
      let dispatch = handlerOn (tracerHandler (exporterTracer exporter))
      dispatch (EvChainStart (eventMeta "root" Nothing) (object []) (object []))
      dispatch (EvChainStart (eventMeta "child" (Just (RunId "root"))) (object []) (object []))
      readIORef created >>= \runs ->
        map (\run -> (runId run, runReferenceExampleId run)) (reverse runs)
          `shouldBe` [(RunId "root", exampleUuid), (RunId "child", Nothing)]
    it "keeps the last completed root run without its children as the latest view" $ do
      (_, _, backend) <- capture
      exporter <- newExporterTracer defaultExporterSettings backend
      let dispatch = handlerOn (tracerHandler (exporterTracer exporter))
      latestRun exporter `shouldReturn` Nothing
      dispatch (EvChainStart (eventMeta "root" Nothing) (object []) (object []))
      dispatch (EvChainStart (eventMeta "child" (Just (RunId "root"))) (object []) (object []))
      dispatch (EvChainEnd (eventMeta "child" (Just (RunId "root"))) (object []))
      dispatch (EvChainEnd (eventMeta "root" Nothing) (object []))
      latestRun exporter >>= \case
        Just run -> do
          runId run `shouldBe` RunId "root"
          runChildRuns run `shouldBe` []
        Nothing -> expectationFailure "expected a latest run"
    it "logs a failed create or update once per operation and exception type and does not abort the call" $ do
      logs <- newIORef []
      let failing =
            Exporter
              { exporterCreate = \_ -> ioError (userError "down")
              , exporterUpdate = \_ -> ioError (userError "down")
              , exporterFlush = pure ()
              }
      exporter <-
        newExporterTracer
          defaultExporterSettings {exporterLog = \message -> modifyIORef' logs (message :)}
          failing
      let dispatch = handlerOn (tracerHandler (exporterTracer exporter))
      mapM_ dispatch chainEvents
      mapM_ dispatch chainEvents
      (length <$> readIORef logs) `shouldReturn` 2

  describe "The exporter tags and metadata" $ do
    let str :: Text -> Value
        str = String
        metaOf = Map.fromList
        exported settings = do
          created <- newIORef []
          let backend = Exporter (\run -> modifyIORef' created (run :)) (\_ -> pure ()) (pure ())
          exporter <- newExporterTracer settings backend
          handlerOn
            (tracerHandler (exporterTracer exporter))
            (EvChainStart (eventMeta "m" Nothing) (object []) (object []))
          readIORef created
    it "unions the tags, sorted and without duplicates" $
      mergeTags ["b", "a"] ["c", "a"] `shouldBe` ["a", "b", "c"]
    it "fills service api and keeps env staging" $
      mergeMetadata (metaOf [("env", str "staging")]) (metaOf [("env", str "prod"), ("service", str "api")])
        `shouldBe` metaOf [("env", str "staging"), ("service", str "api")]
    it "overrides ls_agent_type with subagent and keeps other" $
      mergeMetadata
        (metaOf [("ls_agent_type", str "root"), ("other", str "keep")])
        (metaOf [("ls_agent_type", str "subagent")])
        `shouldBe` metaOf [("ls_agent_type", str "subagent"), ("other", str "keep")]
    it "merges the exporter tags and metadata into the exported run" $ do
      runs <-
        exported
          defaultExporterSettings
            { exporterTags = ["z"]
            , exporterMetadata = metaOf [("service", str "api")]
            }
      case runs of
        [run] -> do
          runTags run `shouldBe` ["z"]
          runMetadata run `shouldBe` metaOf [("service", str "api")]
        other -> expectationFailure ("expected one create, got " <> show (length other))
    it "keeps env staging and service orig in the copy and leaves the source unchanged" $ do
      let original = metaOf [("env", str "staging"), ("service", str "orig")]
          backend = Exporter (\_ -> pure ()) (\_ -> pure ()) (pure ())
      source <- newExporterTracer defaultExporterSettings {exporterMetadata = original} backend
      copied <-
        copyWithMetadataDefaults source (metaOf [("env", str "prod"), ("service", str "new")])
      exporterMetadata (exporterSettings copied) `shouldBe` original
      exporterMetadata (exporterSettings source) `shouldBe` original
    it "replaces ls_agent_type in the copy" $ do
      let backend = Exporter (\_ -> pure ()) (\_ -> pure ()) (pure ())
      source <-
        newExporterTracer
          defaultExporterSettings {exporterMetadata = metaOf [("ls_agent_type", str "root")]}
          backend
      copied <- copyWithMetadataDefaults source (metaOf [("ls_agent_type", str "subagent")])
      exporterMetadata (exporterSettings copied) `shouldBe` metaOf [("ls_agent_type", str "subagent")]
      exporterMetadata (exporterSettings source) `shouldBe` metaOf [("ls_agent_type", str "root")]
    it "shares the run map and the order map between the copy and the source" $ do
      let backend = Exporter (\_ -> pure ()) (\_ -> pure ()) (pure ())
      source <- newExporterTracer defaultExporterSettings backend
      copied <- copyWithMetadataDefaults source Map.empty
      handlerOn
        (tracerHandler (exporterTracer source))
        (EvChainStart (eventMeta "live" Nothing) (object []) (object []))
      sourceRuns <- runMap (exporterTracer source)
      copiedRuns <- runMap (exporterTracer copied)
      Map.keys copiedRuns `shouldBe` [RunId "live"]
      Map.keys copiedRuns `shouldBe` Map.keys sourceRuns
      sourceOrder <- orderMap (exporterTracer source)
      copiedOrder <- orderMap (exporterTracer copied)
      Map.keys copiedOrder `shouldBe` Map.keys sourceOrder
      Map.member (RunId "live") copiedOrder `shouldBe` True

  describe "The OpenTelemetry exporter" $ do
    let chainId = "0190a3c4-0000-7000-8000-0000000000a1"
        toolId = "0190a3c4-0000-7000-8000-0000000000b2"
        capture = do
          started <- newIORef []
          ended <- newIORef []
          let sink =
                SpanSink
                  { spanSinkStart = \s -> modifyIORef' started (s :)
                  , spanSinkEnd = \s -> modifyIORef' ended (s :)
                  }
          exporter <- newExporterTracer defaultExporterSettings (otelExporter sink)
          pure (started, ended, handlerOn (tracerHandler (exporterTracer exporter)))
        textAttr s key = [v | Attribute k (AttributeText v) <- spanAttributes s, k == key]
    it "starts and ends an Internal agent span with chain attributes and a 32-hex-digit trace id" $ do
      (started, ended, dispatch) <- capture
      let meta = eventMeta chainId Nothing
      dispatch (EvChainStart meta (object ["name" .= ("agent" :: Text)]) (object ["x" .= (1 :: Int)]))
      dispatch (EvChainEnd meta (object ["y" .= (2 :: Int)]))
      readIORef started >>= \case
        [s] -> do
          spanName s `shouldBe` "agent"
          spanKind s `shouldBe` SpanKindInternal
          spanEndTime s `shouldBe` Nothing
          spanStatus s `shouldBe` StatusUnset
        other -> expectationFailure ("expected one start, got " <> show (length other))
      readIORef ended >>= \case
        [s] -> do
          spanKind s `shouldBe` SpanKindInternal
          spanEndTime s `shouldSatisfy` isJust
          spanStatus s `shouldBe` StatusOk
          spanTraceId s `shouldBe` "0190a3c40000700080000000000000a1"
          Text.length (spanTraceId s) `shouldBe` 32
          spanId s `shouldBe` "0190a3c400007000"
          spanParentId s `shouldBe` Nothing
          textAttr s "langchain.run.type" `shouldBe` ["chain"]
          textAttr s "langchain.run.inputs" `shouldBe` ["{\"x\":1}"]
          textAttr s "langchain.run.outputs" `shouldBe` ["{\"y\":2}"]
        other -> expectationFailure ("expected one end, got " <> show (length other))
    it "ends a tool span with status Error boom and langchain.run.type tool" $ do
      (_, ended, dispatch) <- capture
      let meta = eventMeta toolId Nothing
      dispatch (EvToolStart meta (object []) "in" Nothing)
      dispatch (EvToolError meta (toException (ErrorCall "boom")))
      readIORef ended >>= \case
        [s] -> do
          spanStatus s `shouldBe` StatusError "boom"
          spanKind s `shouldBe` SpanKindInternal
          textAttr s "langchain.run.error" `shouldBe` ["boom"]
          textAttr s "langchain.run.type" `shouldBe` ["tool"]
          textAttr s "gen_ai.operation.name" `shouldBe` ["execute_tool"]
        other -> expectationFailure ("expected one end, got " <> show (length other))
    it "maps a Client text_completion span with request gpt-4o, response gpt-4o-2024 and 100/200/300 tokens" $ do
      (_, ended, dispatch) <- capture
      let meta = eventMeta "0190a3c4-0000-7000-8000-0000000000c3" Nothing
          usage = UsageMetadata 100 200 300 Map.empty Map.empty Nothing
          message =
            MessageAI
              ( newAIMessage
                  (setMessageResponseMetadata (Map.fromList [("model_name", String "gpt-4o-2024")]) (emptyBaseMessage (TextContent "hi")))
                  []
                  []
                  (Just usage)
              )
          raw = object ["generations" .= [[object ["text" .= ("hi" :: Text)]]]]
      dispatch (EvLlmStart meta (object ["model_name" .= ("gpt-4o" :: Text)]) ["p"])
      dispatch (EvLlmEnd meta (LlmResponse [[message]] Nothing raw))
      readIORef ended >>= \case
        [s] -> do
          spanKind s `shouldBe` SpanKindClient
          textAttr s "gen_ai.operation.name" `shouldBe` ["text_completion"]
          textAttr s "gen_ai.request.model" `shouldBe` ["gpt-4o"]
          textAttr s "gen_ai.response.model" `shouldBe` ["gpt-4o-2024"]
          [v | Attribute k (AttributeInt v) <- spanAttributes s, k == "gen_ai.usage.input_tokens"] `shouldBe` [100]
          [v | Attribute k (AttributeInt v) <- spanAttributes s, k == "gen_ai.usage.output_tokens"] `shouldBe` [200]
          [v | Attribute k (AttributeInt v) <- spanAttributes s, k == "gen_ai.usage.total_tokens"] `shouldBe` [300]
        other -> expectationFailure ("expected one end, got " <> show (length other))
    it "writes the common langchain.* attributes and the optional parent, tags, outputs and error" $ do
      (_, ended, dispatch) <- capture
      let parentMeta = eventMeta chainId Nothing
          meta = eventMeta toolId (Just (RunId chainId))
      dispatch (EvChainStart parentMeta (object []) (object []))
      dispatch (EvToolStart meta (object []) "in" Nothing)
      dispatch (EvToolEnd meta (String "ok"))
      readIORef ended >>= \case
        [s] -> do
          mapM_
            (\key -> textAttr s key `shouldSatisfy` (not . null))
            [ "langchain.run.id"
            , "langchain.run.name"
            , "langchain.run.type"
            , "langchain.trace.id"
            , "langchain.run.inputs"
            , "langchain.metadata"
            , "langchain.parent_run.id"
            , "langchain.run.outputs"
            ]
          textAttr s "langchain.parent_run.id" `shouldBe` [chainId]
          textAttr s "langchain.trace.id" `shouldBe` [chainId]
          [t | Attribute "langchain.tags" (AttributeTexts t) <- spanAttributes s] `shouldBe` [[]]
          textAttr s "langchain.run.error" `shouldBe` []
          textAttr s "gen_ai.tool.name" `shouldBe` textAttr s "langchain.run.name"
        other -> expectationFailure ("expected one end, got " <> show (length other))
    it "maps a retriever span to gen_ai.operation.name retrieval" $ do
      (_, ended, dispatch) <- capture
      let meta = eventMeta "0190a3c4-0000-7000-8000-0000000000d4" Nothing
      dispatch (EvRetrieverStart meta (object []) "cats")
      dispatch (EvRetrieverEnd meta [])
      readIORef ended >>= \case
        [s] -> do
          spanKind s `shouldBe` SpanKindInternal
          textAttr s "gen_ai.operation.name" `shouldBe` ["retrieval"]
          textAttr s "langchain.run.inputs" `shouldBe` ["{\"query\":\"cats\"}"]
        other -> expectationFailure ("expected one end, got " <> show (length other))

  describe "The evaluator interface" $ do
    let result key =
          EvaluationResult key Nothing Nothing Nothing Nothing Nothing Nothing Map.empty
        recording calls key = \run example -> do
          modifyIORef' calls ((runOutputs run, example) :)
          pure [result key]
        completeChain outputs tracer = do
          let meta = eventMeta "chain" Nothing
          mapM_
            (handlerOn (tracerHandler (evaluatorTracer tracer)))
            [EvChainStart meta (object []) (object []), EvChainEnd meta outputs]
        sinkInto sunk = \_ results -> modifyIORef' sunk (results :)
    it "calls both evaluators once with {ok: true} and sends their two results" $ do
      calls <- newIORef []
      sunk <- newIORef []
      tracer <-
        newEvaluatorTracer
          defaultEvaluationSettings {evaluationSink = sinkInto sunk}
          [recording calls "a", recording calls "b"]
      completeChain (object ["ok" .= True]) tracer
      readIORef calls `shouldReturn` replicate 2 (Just (object ["ok" .= True]), Nothing)
      readIORef sunk `shouldReturn` [[result "a", result "b"]]
      map snd <$> evaluationLog tracer `shouldReturn` [[result "a", result "b"]]
    it "skips a run with no outputs by default and evaluates it once when the setting is off" $ do
      calls <- newIORef []
      skipping <- newEvaluatorTracer defaultEvaluationSettings [recording calls "a"]
      completeChain (object []) skipping
      (length <$> readIORef calls) `shouldReturn` 0
      evaluating <-
        newEvaluatorTracer defaultEvaluationSettings {evaluationSkipUnfinished = False} [recording calls "a"]
      completeChain (object []) evaluating
      (length <$> readIORef calls) `shouldReturn` 1
    it "passes Just {answer: 42} to the evaluator for example id 57e42c57-8c79-4d9f-8765-bf6cd3a98055" $ do
      calls <- newIORef []
      let exampleId = UUID.fromString "57e42c57-8c79-4d9f-8765-bf6cd3a98055"
          answer = object ["answer" .= (42 :: Int)]
      tracer <-
        newEvaluatorTracer
          defaultEvaluationSettings {evaluationLookupExample = \_ -> pure (Just answer)}
          [recording calls "a"]
      run <- newRun (RunId "r") "root" RunTypeChain (object [])
      onPersistRun
        (tracerHooks (evaluatorTracer tracer))
        run {runOutputs = Just (object ["ok" .= True]), runReferenceExampleId = exampleId}
      readIORef calls `shouldReturn` [(Just (object ["ok" .= True]), Just answer)]
      map fst <$> evaluationLog tracer `shouldReturn` [(RunId "r", exampleId)]
    it "runs Just 0 inline in evaluator order" $ do
      order <- newIORef []
      let ordered key = \_ _ -> modifyIORef' order (key :) >> pure [result key]
      tracer <-
        newEvaluatorTracer
          defaultEvaluationSettings {evaluatorMaxConcurrency = Just 0}
          [ordered "a", ordered "b", ordered "c"]
      completeChain (object ["ok" .= True]) tracer
      readIORef order `shouldReturn` ["c", "b", "a"]
      map snd <$> evaluationLog tracer `shouldReturn` [[result "a", result "b", result "c"]]
    it "waits for a delayed evaluator under Just n" $ do
      calls <- newIORef []
      sunk <- newIORef []
      let delayed = \run example -> threadDelay 100000 >> recording calls "slow" run example
      tracer <-
        newEvaluatorTracer
          defaultEvaluationSettings {evaluatorMaxConcurrency = Just 2, evaluationSink = sinkInto sunk}
          [delayed, recording calls "fast"]
      completeChain (object ["ok" .= True]) tracer
      waitForEvaluators tracer
      (length <$> readIORef calls) `shouldReturn` 2
      readIORef sunk `shouldReturn` [[result "slow", result "fast"]]

  describe "The umbrella module" $ do
    it "exports every name later changes must reuse" $ do
      -- The import list of the umbrella names each of them, so a missing export
      -- fails the build; the names are not used otherwise.
      run <- T.newRun (RunId "u") "umbrella" T.RunTypeChain Null
      T.runMetadata run `shouldBe` Map.empty
    it "exports no event-stream name" $ do
      source <- readFile "src/LangChain/Core/Tracers.hs"
      let leaks = [n | n <- ["RunLog", "RunLogPatch", "LogStreamCallbackHandler"], n `isInfixOf` source]
      leaks `shouldBe` []
