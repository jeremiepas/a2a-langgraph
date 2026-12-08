module Main (main) where

import LangChain.Core.Tools.BaseSpec qualified as ToolsBaseSpec
import LangChain.Core.Tools.ConvertSpec qualified as ToolsConvertSpec
import LangChain.Core.Tools.LicenseSpec qualified as ToolsLicenseSpec
import LangChain.Core.Tools.RenderSpec qualified as ToolsRenderSpec
import LangChain.Core.Tools.SimpleSpec qualified as ToolsSimpleSpec
import LangChain.Core.Tools.StructuredSpec qualified as ToolsStructuredSpec
import LangChain.Core.ToolsSpec qualified as ToolsSpec
import LangChain.Core.Utils.FunctionCallingSpec qualified as FunctionCallingSpec
import LangChain.Core.Utils.JsonSchemaSpec qualified as JsonSchemaSpec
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
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  ToolsBaseSpec.spec
  ToolsConvertSpec.spec
  ToolsLicenseSpec.spec
  ToolsRenderSpec.spec
  ToolsSimpleSpec.spec
  ToolsStructuredSpec.spec
  ToolsSpec.spec
  FunctionCallingSpec.spec
  JsonSchemaSpec.spec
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
