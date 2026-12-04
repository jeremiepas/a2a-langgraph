module Main (main) where

import LangGraph.Checkpoint.Conformance.CapabilitiesSpec qualified as CapabilitiesSpec
import LangGraph.Checkpoint.Conformance.InitializerSpec qualified as InitializerSpec
import LangGraph.Checkpoint.Conformance.Spec.CopyThreadSpec qualified as CopyThreadSpec
import LangGraph.Checkpoint.Conformance.Spec.DeleteForRunsSpec qualified as DeleteForRunsSpec
import LangGraph.Checkpoint.Conformance.Spec.DeleteThreadSpec qualified as DeleteThreadSpec
import LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistorySpec qualified as DeltaChannelHistorySpec
import LangGraph.Checkpoint.Conformance.Spec.GetTupleSpec qualified as GetTupleSpec
import LangGraph.Checkpoint.Conformance.Spec.ListSpec qualified as ListSpec
import LangGraph.Checkpoint.Conformance.Spec.PutSpec qualified as PutSpec
import LangGraph.Checkpoint.Conformance.Spec.PruneSpec qualified as PruneSpec
import LangGraph.Checkpoint.Conformance.Spec.PutWritesSpec qualified as PutWritesSpec
import LangGraph.Checkpoint.Conformance.ReportSpec qualified as ReportSpec
import LangGraph.Checkpoint.Conformance.SelfCheckSpec qualified as SelfCheckSpec
import LangGraph.Checkpoint.Conformance.TestUtilsSpec qualified as TestUtilsSpec
import LangGraph.Checkpoint.Conformance.ValidateSpec qualified as ValidateSpec
import LangGraph.Checkpoint.Conformance.ValueSpec qualified as ValueSpec
import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  CapabilitiesSpec.spec
  ConformanceSpec.spec
  InitializerSpec.spec
  CopyThreadSpec.spec
  DeleteForRunsSpec.spec
  DeleteThreadSpec.spec
  DeltaChannelHistorySpec.spec
  GetTupleSpec.spec
  ListSpec.spec
  PutSpec.spec
  PutWritesSpec.spec
  ReportSpec.spec
  PruneSpec.spec
  SelfCheckSpec.spec
  TestUtilsSpec.spec
  ValidateSpec.spec
  ValueSpec.spec
