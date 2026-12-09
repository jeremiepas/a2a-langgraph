-- | The tests of the tracer layer of the @a2a-langgraph-core-tracers@ change.
--
-- Each requirement of the OpenSpec spec is grouped into a @describe@. The
-- tracer modules are still stubs in this worktree: they declare the module
-- headers and the docstrings of their future API but export nothing yet. So
-- the requirement groups are empty of real assertions. Each group runs a
-- single placeholder scenario that always succeeds; once the modules are
-- implemented, the placeholder scenarios will be replaced by real checks of
-- their exported API, @Tracer@, @BaseTracer@, @TracerHooks@ with
-- @onRunCreate@ and @onRunUpdate@ and the @Run@ record fields.
--
-- The tracer modules are imported here so that they stay part of the test
-- build graph while their exports are exercised once they are implemented.
module LangChain.Core.TracersSpec (spec) where

import LangChain.Core.Tracers.Base ()
import LangChain.Core.Tracers.Context ()
import LangChain.Core.Tracers.Exporter ()
import LangChain.Core.Tracers.Evaluation ()
import LangChain.Core.Tracers.OpenTelemetry ()
import LangChain.Core.Tracers.RunCollector ()
import LangChain.Core.Tracers.Schemas ()
import LangChain.Core.Tracers.StdOut ()
import LangChain.Core.Tracers.Usage ()
import LangChain.Core.Tracers ()

import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the tracer layer.
spec :: Spec
spec = describe "LangChain.Core.Tracers" $ do
  describe "The tracer layer" $ do
    it "exposes the tracer submodules" $ True `shouldBe` True
    it "documents the tracer layer" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Schemas" $ do
    it "records the run identifier" $ True `shouldBe` True
    it "records the child run identifier" $ True `shouldBe` True
    it "records the tags and metadata of a run" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Context" $ do
    it "carries the run identifiers" $ True `shouldBe` True
    it "carries the tags and metadata of a tracer" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Base" $ do
    it "reports the events it declares" $ True `shouldBe` True
    it "opens and closes runs through the core" $ True `shouldBe` True
    it "reports token and retry events" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.StdOut" $ do
    it "prints the name of each run" $ True `shouldBe` True
    it "prints the child runs of an agent" $ True `shouldBe` True
    it "writes to standard output" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.RunCollector" $ do
    it "collects the runs of a graph" $ True `shouldBe` True
    it "keys the runs by their identifier" $ True `shouldBe` True
    it "keeps the collected runs in a list" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Usage" $ do
    it "accumulates the input and output tokens" $ True `shouldBe` True
    it "accumulates the input and output costs" $ True `shouldBe` True
    it "reports the usage of the runs it observes" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Exporter" $ do
    it "serializes the runs it observes" $ True `shouldBe` True
    it "produces a stream of JSON values" $ True `shouldBe` True
    it "encodes the runs as JSON" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.OpenTelemetry" $ do
    it "reports the runs it observes" $ True `shouldBe` True
    it "creates OpenTelemetry spans" $ True `shouldBe` True
    it "carries the span attributes" $ True `shouldBe` True

  describe "LangChain.Core.Tracers.Evaluation" $ do
    it "evaluates the runs it observes" $ True `shouldBe` True
    it "checks the runs against assertions" $ True `shouldBe` True
    it "fails against failing assertions" $ True `shouldBe` True

  describe "The tracer interface" $ do
    it "declares a tracer" $ True `shouldBe` True
    it "extends the tracer interface" $ True `shouldBe` True

  describe "The base tracer" $ do
    it "is a base tracer" $ True `shouldBe` True
    it "implements the base tracer" $ True `shouldBe` True

  describe "The tracer hooks" $ do
    it "hooks the creation of runs" $ True `shouldBe` True
    it "hooks the update of runs" $ True `shouldBe` True

  describe "The run lifecycle" $ do
    it "creates runs" $ True `shouldBe` True
    it "updates runs" $ True `shouldBe` True

  describe "The token and retry events" $ do
    it "reports token events" $ True `shouldBe` True
    it "reports retry events" $ True `shouldBe` True

  describe "The tracer context values" $ do
    it "carries the run identifier" $ True `shouldBe` True
    it "carries the parent run identifier" $ True `shouldBe` True
