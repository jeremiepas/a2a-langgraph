module Main (main) where

import LangGraph.Cache.MemoryCacheSpec qualified as MemoryCacheSpec
import LangGraph.Cache.SqliteCacheSpec qualified as SqliteCacheSpec
import LangGraph.Checkpoint.BaseSpec qualified as BaseSpec
import LangGraph.Checkpoint.Conformance.CapabilitiesSpec qualified as CapabilitiesSpec
import LangGraph.Checkpoint.Conformance.InitializerSpec qualified as InitializerSpec
import LangGraph.Checkpoint.Conformance.ReportSpec qualified as ReportSpec
import LangGraph.Checkpoint.Conformance.SelfCheckSpec qualified as SelfCheckSpec
import LangGraph.Checkpoint.Conformance.Spec.CopyThreadSpec qualified as CopyThreadSpec
import LangGraph.Checkpoint.Conformance.Spec.DeleteForRunsSpec qualified as DeleteForRunsSpec
import LangGraph.Checkpoint.Conformance.Spec.DeleteThreadSpec qualified as DeleteThreadSpec
import LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistorySpec qualified as DeltaChannelHistorySpec
import LangGraph.Checkpoint.Conformance.Spec.GetTupleSpec qualified as GetTupleSpec
import LangGraph.Checkpoint.Conformance.Spec.ListSpec qualified as ListSpec
import LangGraph.Checkpoint.Conformance.Spec.PruneSpec qualified as PruneSpec
import LangGraph.Checkpoint.Conformance.Spec.PutSpec qualified as PutSpec
import LangGraph.Checkpoint.Conformance.Spec.PutWritesSpec qualified as ConformancePutWritesSpec
import LangGraph.Checkpoint.Conformance.TestUtilsSpec qualified as TestUtilsSpec
import LangGraph.Checkpoint.Conformance.ValidateSpec qualified as ValidateSpec
import LangGraph.Checkpoint.Conformance.ValueSpec qualified as ValueSpec
import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import LangGraph.Checkpoint.DeltaFixtures qualified as DeltaFixtures
import LangGraph.Checkpoint.DeltaHistorySpec qualified as DeltaHistorySpec
import LangGraph.Checkpoint.IdSpec qualified as IdSpec
import LangGraph.Checkpoint.MemorySpec qualified as MemorySpec
import LangGraph.Checkpoint.PutWritesSpec qualified as PutWritesSpec
import LangGraph.Checkpoint.Serde.AllowlistSpec qualified as AllowlistSpec
import LangGraph.Checkpoint.Serde.EncryptedSpec qualified as EncryptedSpec
import LangGraph.Checkpoint.Serde.EventHooksSpec qualified as EventHooksSpec
import LangGraph.Checkpoint.Serde.SerdeSpec qualified as SerdeSpec
import LangGraph.LicenseSpec qualified as LicenseSpec
import LangGraph.Store.BaseStoreSpec qualified as BaseStoreSpec
import LangGraph.Store.EmbedSpec qualified as EmbedSpec
import LangGraph.Store.FilterSpec qualified as FilterSpec
import LangGraph.Store.LicenseSpec qualified as StoreLicenseSpec
import LangGraph.Store.MemoryStoreSpec qualified as MemoryStoreSpec
import LangGraph.Store.SqliteSchemaSpec qualified as SqliteSchemaSpec
import LangGraph.Store.SqliteStoreSpec qualified as SqliteStoreSpec
import LangGraph.Store.StoreInterfaceSpec qualified as StoreInterfaceSpec
import Network.A2A.ClientSpec qualified as ClientSpec
import Network.A2A.IntegrationSpec qualified as IntegrationSpec
import Network.A2A.Internal.JsonSpec qualified as JsonSpec
import Network.A2A.Internal.SseSpec qualified as SseSpec
import Network.A2A.JsonRpcSpec qualified as JsonRpcSpec
import Network.A2A.ServerSpec qualified as ServerSpec
import Network.A2A.TaskStoreSpec qualified as TaskStoreSpec
import Network.A2A.TypesSpec qualified as TypesSpec
import LangChain.Core.Runnables.AsciiSpec qualified as RunnablesAsciiSpec
import LangChain.Core.Runnables.BranchRouterSpec qualified as RunnablesBranchRouterSpec
import LangChain.Core.Runnables.FallbacksSpec qualified as RunnablesFallbacksSpec
import LangChain.Core.Runnables.GraphSpec qualified as RunnablesGraphSpec
import LangChain.Core.Runnables.HistorySpec qualified as RunnablesHistorySpec
import LangChain.Core.Runnables.IterSpec qualified as RunnablesIterSpec
import LangChain.Core.Runnables.ListenersSpec qualified as RunnablesListenersSpec
import LangChain.Core.Runnables.MermaidSpec qualified as RunnablesMermaidSpec
import LangChain.Core.Runnables.PassthroughSpec qualified as RunnablesPassthroughSpec
import LangChain.Core.Runnables.RetrySpec qualified as RunnablesRetrySpec
import LangChain.Core.Runnables.RunnablesSpec qualified as RunnablesSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  MemoryCacheSpec.spec
  SqliteCacheSpec.spec
  BaseSpec.spec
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
  DeltaFixtures.spec
  DeltaHistorySpec.spec
  IdSpec.spec
  MemorySpec.spec
  PutWritesSpec.spec
  AllowlistSpec.spec
  EncryptedSpec.spec
  EventHooksSpec.spec
  SerdeSpec.spec
  LicenseSpec.spec
  BaseStoreSpec.spec
  EmbedSpec.spec
  FilterSpec.spec
  StoreLicenseSpec.spec
  MemoryStoreSpec.spec
  SqliteSchemaSpec.spec
  SqliteStoreSpec.spec
  StoreInterfaceSpec.spec
  ClientSpec.spec
  IntegrationSpec.spec
  JsonSpec.spec
  SseSpec.spec
  JsonRpcSpec.spec
  ServerSpec.spec
  TaskStoreSpec.spec
  TypesSpec.spec
  RunnablesAsciiSpec.spec
  RunnablesBranchRouterSpec.spec
  RunnablesFallbacksSpec.spec
  RunnablesGraphSpec.spec
  RunnablesHistorySpec.spec
  RunnablesIterSpec.spec
  RunnablesListenersSpec.spec
  RunnablesMermaidSpec.spec
  RunnablesPassthroughSpec.spec
  RunnablesRetrySpec.spec
  RunnablesSpec.spec
