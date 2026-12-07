module Main (main) where

import LangGraph.Checkpoint.BaseSpec qualified as BaseSpec
import LangGraph.Checkpoint.DeltaFixtures qualified as DeltaFixtures
import LangGraph.Checkpoint.DeltaHistorySpec qualified as DeltaHistorySpec
import LangGraph.Checkpoint.IdSpec qualified as IdSpec
import LangGraph.Checkpoint.MemorySpec qualified as MemorySpec
import LangGraph.Checkpoint.Sqlite.ConcurrencySpec qualified as SqliteConcurrencySpec
import LangGraph.Checkpoint.Sqlite.ConformanceSpec qualified as SqliteConformanceSpec
import LangGraph.Checkpoint.Sqlite.DeltaSpec qualified as SqliteDeltaSpec
import LangGraph.Checkpoint.Sqlite.ListSpec qualified as SqliteListSpec
import LangGraph.Checkpoint.Sqlite.OperationsSpec qualified as SqliteOperationsSpec
import LangGraph.Checkpoint.Sqlite.SchemaSpec qualified as SchemaSpec
import LangGraph.Checkpoint.PutWritesSpec qualified as PutWritesSpec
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
import LangGraph.Checkpoint.Conformance.Spec.PutWritesSpec qualified as ConformancePutWritesSpec
import LangGraph.Checkpoint.Conformance.ReportSpec qualified as ReportSpec
import LangGraph.Checkpoint.Conformance.SelfCheckSpec qualified as SelfCheckSpec
import LangGraph.Checkpoint.Conformance.TestUtilsSpec qualified as TestUtilsSpec
import LangGraph.Checkpoint.Conformance.ValidateSpec qualified as ValidateSpec
import LangGraph.Checkpoint.Conformance.ValueSpec qualified as ValueSpec
import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  BaseSpec.spec
  DeltaFixtures.spec
  DeltaHistorySpec.spec
  IdSpec.spec
  MemorySpec.spec
  SchemaSpec.spec
  SqliteConcurrencySpec.spec
  SqliteConformanceSpec.spec
  SqliteDeltaSpec.spec
  SqliteListSpec.spec
  SqliteOperationsSpec.spec
  PutWritesSpec.spec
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
  ConformancePutWritesSpec.spec
  ReportSpec.spec
  PruneSpec.spec
  SelfCheckSpec.spec
  TestUtilsSpec.spec
  ValidateSpec.spec
  ValueSpec.spec
