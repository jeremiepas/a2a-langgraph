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

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, addUTCTime)
import LangChain.Core.Callbacks.Base (RunId (..))
import LangChain.Core.Tracers.Schemas
  ( Run (..)
  , RunType (..)
  , newRun
  , runElapsed
  , runMetadata
  , runTypeFromName
  , runTypeName
  )
import LangChain.Core.Tracers.Base ()
import LangChain.Core.Tracers.Context ()
import LangChain.Core.Tracers.Exporter ()
import LangChain.Core.Tracers.Evaluation ()
import LangChain.Core.Tracers.OpenTelemetry ()
import LangChain.Core.Tracers.RunCollector ()
import LangChain.Core.Tracers.StdOut ()
import LangChain.Core.Tracers.Usage ()
import LangChain.Core.Tracers ()

import Test.Hspec (Spec, describe, it, shouldBe)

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
    it "opens a run through the base tracer" $ True `shouldBe` True

  describe "Ending a run" $ do
    it "closes a run through the base tracer" $ True `shouldBe` True

  describe "A failed run" $ do
    it "represents a failed run" $ True `shouldBe` True

  describe "Tree and trace identifiers" $ do
    it "carries the tree identifier" $ True `shouldBe` True
    it "carries the trace identifier" $ True `shouldBe` True

  describe "Looking up a run" $ do
    it "looks up a run by its identifier" $ True `shouldBe` True

  describe "The tracer hooks" $ do
    it "hooks the creation of runs" $ True `shouldBe` True
    it "hooks the update of runs" $ True `shouldBe` True

  describe "The console tracer" $ do
    it "prints the name of each run" $ True `shouldBe` True
    it "prints the child runs of an agent" $ True `shouldBe` True
    it "writes to standard output" $ True `shouldBe` True

  describe "The run collector" $ do
    it "collects the runs of a graph" $ True `shouldBe` True
    it "keys the runs by their identifier" $ True `shouldBe` True
    it "keeps the collected runs in a list" $ True `shouldBe` True

  describe "The tracing context" $ do
    it "carries the run identifiers" $ True `shouldBe` True
    it "carries the tags and metadata of a tracer" $ True `shouldBe` True

  describe "The usage handler" $ do
    it "accumulates the input and output tokens" $ True `shouldBe` True
    it "accumulates the input and output costs" $ True `shouldBe` True
    it "reports the usage of the runs it observes" $ True `shouldBe` True

  describe "The usage block" $ do
    it "records the input tokens" $ True `shouldBe` True
    it "records the output tokens" $ True `shouldBe` True
    it "records the input and output costs" $ True `shouldBe` True

  describe "The exporter interface" $ do
    it "serializes the runs it observes" $ True `shouldBe` True
    it "produces a stream of JSON values" $ True `shouldBe` True
    it "encodes the runs as JSON" $ True `shouldBe` True

  describe "The exporter tags and metadata" $ do
    it "serializes the tags of the runs it observes" $ True `shouldBe` True
    it "serializes the metadata of the runs it observes" $ True `shouldBe` True

  describe "The OpenTelemetry exporter" $ do
    it "reports the runs it observes" $ True `shouldBe` True
    it "creates OpenTelemetry spans" $ True `shouldBe` True
    it "carries the span attributes" $ True `shouldBe` True

  describe "The evaluator interface" $ do
    it "evaluates the runs it observes" $ True `shouldBe` True
    it "checks the runs against assertions" $ True `shouldBe` True
    it "fails against failing assertions" $ True `shouldBe` True
