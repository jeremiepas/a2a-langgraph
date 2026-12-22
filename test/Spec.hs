module Main (main) where

import LangChain.Core.CachesSpec qualified as CachesSpec
import LangChain.Core.Callbacks.AgentsSpec qualified as CallbacksAgentsSpec
import LangChain.Core.Callbacks.BaseSpec qualified as CallbacksBaseSpec
import LangChain.Core.Callbacks.ConfigSpec qualified as CallbacksConfigSpec
import LangChain.Core.Callbacks.FakeModelsSpec qualified as CallbacksFakeModelsSpec
import LangChain.Core.Callbacks.FileSpec qualified as CallbacksFileSpec
import LangChain.Core.Callbacks.InputSpec qualified as CallbacksInputSpec
import LangChain.Core.Callbacks.LicenseSpec qualified as CallbacksLicenseSpec
import LangChain.Core.Callbacks.ManagerSpec qualified as CallbacksManagerSpec
import LangChain.Core.Callbacks.ReExportSpec qualified as CallbacksReExportSpec
import LangChain.Core.Callbacks.RetrySpec qualified as CallbacksRetrySpec
import LangChain.Core.Callbacks.RootListenersSpec qualified as CallbacksRootListenersSpec
import LangChain.Core.Callbacks.StdOutSpec qualified as CallbacksStdOutSpec
import LangChain.Core.Callbacks.StreamingStdOutSpec qualified as CallbacksStreamingStdOutSpec
import LangChain.Core.Embeddings.FakeSpec qualified as EmbeddingsFakeSpec
import LangChain.Core.Embeddings.LicenseSpec qualified as EmbeddingsLicenseSpec
import LangChain.Core.Embeddings.VectorStore.InMemorySpec qualified as EmbeddingsInMemorySpec
import LangChain.Core.Embeddings.VectorStore.UtilsSpec qualified as EmbeddingsUtilsSpec
import LangChain.Core.EmbeddingsSpec qualified as EmbeddingsSpec
import LangChain.Core.GlobalsSpec qualified as GlobalsSpec
import LangChain.Core.LanguageModels.BaseSpec qualified as LanguageModelsBaseSpec
import LangChain.Core.LanguageModels.ChatModelsSpec qualified as LanguageModelsChatModelsSpec
import LangChain.Core.LanguageModels.FakeSpec qualified as LanguageModelsFakeSpec
import LangChain.Core.LanguageModels.ModelProfileSpec qualified as LanguageModelsModelProfileSpec
import LangChain.Core.LanguageModels.Stream.BridgeSpec qualified as BridgeSpec
import LangChain.Core.LanguageModels.Stream.FinishSpec qualified as FinishSpec
import LangChain.Core.LanguageModels.Stream.GatewaySpec qualified as GatewaySpec
import LangChain.Core.LanguageModels.Stream.LicenseSpec qualified as StreamLicenseSpec
import LangChain.Core.LanguageModels.Stream.ModelSpec qualified as StreamModelSpec
import LangChain.Core.LanguageModels.Stream.TypesSpec qualified as StreamTypesSpec
import LangChain.Core.LanguageModels.StreamSpec qualified as StreamUmbrellaSpec
import LangChain.Core.LanguageModels.StructuredSpec qualified as LanguageModelsStructuredSpec
import LangChain.Core.LanguageModelsSpec qualified as LanguageModelsSpec
import LangChain.Core.LoadSpec qualified as LoadSpec
import LangChain.Core.Messages.AISpec qualified as MessagesAISpec
import LangChain.Core.Messages.BaseSpec qualified as MessagesBaseSpec
import LangChain.Core.Messages.ChatSpec qualified as MessagesChatSpec
import LangChain.Core.Messages.Content.BedrockConverseSpec qualified as BedrockConverseSpec
import LangChain.Core.Messages.Content.GoogleGenAISpec qualified as GoogleGenAISpec
import LangChain.Core.Messages.Content.GroqSpec qualified as GroqSpec
import LangChain.Core.Messages.Content.LangChainV0Spec qualified as LangChainV0Spec
import LangChain.Core.Messages.Content.NormalizeSpec qualified as NormalizeSpec
import LangChain.Core.Messages.Content.OpenAISpec qualified as OpenAISpec
import LangChain.Core.Messages.Content.AbsenceSpec qualified as ContentAbsenceSpec
import LangChain.Core.Messages.Content.RegistrySpec qualified as RegistrySpec
import LangChain.Core.Messages.ContentSpec qualified as MessagesContentSpec
import LangChain.Core.Messages.FunctionSpec qualified as MessagesFunctionSpec
import LangChain.Core.Messages.HumanSpec qualified as MessagesHumanSpec
import LangChain.Core.Messages.LicenseSpec qualified as MessagesLicenseSpec
import LangChain.Core.Messages.MergeSpec qualified as MessagesMergeSpec
import LangChain.Core.Messages.ModifierSpec qualified as MessagesModifierSpec
import LangChain.Core.Messages.NotificationSpec qualified as MessagesNotificationSpec
import LangChain.Core.Messages.SystemSpec qualified as MessagesSystemSpec
import LangChain.Core.Messages.ToolSpec qualified as MessagesToolSpec
import LangChain.Core.Messages.TypesSpec qualified as MessagesTypesSpec
import LangChain.Core.Messages.UsageSpec qualified as MessagesUsageSpec
import LangChain.Core.Messages.UtilsSpec qualified as MessagesUtilsSpec
import LangChain.Core.OutputsSpec qualified as OutputsSpec
import LangChain.Core.RateLimitersSpec qualified as RateLimitersSpec
import LangChain.Core.TracersSpec qualified as TracersSpec
import LangChain.Core.Tools.BaseSpec qualified as ToolsBaseSpec
import LangChain.Core.Tools.ConvertSpec qualified as ToolsConvertSpec
import LangChain.Core.Tools.LicenseSpec qualified as ToolsLicenseSpec
import LangChain.Core.Tools.RenderSpec qualified as ToolsRenderSpec
import LangChain.Core.Tools.SimpleSpec qualified as ToolsSimpleSpec
import LangChain.Core.Tools.StructuredSpec qualified as ToolsStructuredSpec
import LangChain.Core.ToolsSpec qualified as ToolsSpec
import LangChain.Core.Utils.FunctionCallingSpec qualified as FunctionCallingSpec
import LangChain.Core.Utils.JsonSchemaSpec qualified as JsonSchemaSpec
import LangChain.Core.Tracers.StreamSpec qualified as StreamSpec

import LangGraph.Cache.CacheKeySpec qualified as CacheKeySpec
import LangGraph.Cache.MemoryCacheSpec qualified as MemoryCacheSpec
import LangGraph.Cache.SqliteCacheSpec qualified as SqliteCacheSpec
import LangGraph.Channels.AnyValueSpec qualified as AnyValueSpec
import LangGraph.Channels.BaseSpec qualified as ChannelsBaseSpec
import LangGraph.Channels.BinaryOperatorAggregateSpec qualified as BinaryOperatorAggregateSpec
import LangGraph.Channels.CheckpointSpec qualified as CheckpointSpec
import LangGraph.Channels.DeclareSpec qualified as DeclareSpec
import LangGraph.Channels.DeltaSpec qualified as DeltaSpec
import LangGraph.Channels.EphemeralValueSpec qualified as EphemeralValueSpec
import LangGraph.Channels.LastValueSpec qualified as LastValueSpec
import LangGraph.Channels.LicenseSpec qualified as ChannelsLicenseSpec
import LangGraph.Channels.NamedBarrierValueSpec qualified as NamedBarrierValueSpec
import LangGraph.Channels.TopicSpec qualified as TopicSpec
import LangGraph.Channels.UntrackedValueSpec qualified as UntrackedValueSpec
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
import LangGraph.Checkpoint.Sqlite.ConcurrencySpec qualified as SqliteConcurrencySpec
import LangGraph.Checkpoint.Sqlite.ConformanceSpec qualified as SqliteConformanceSpec
import LangGraph.Checkpoint.Sqlite.DeltaSpec qualified as SqliteDeltaSpec
import LangGraph.Checkpoint.Sqlite.ListSpec qualified as SqliteListSpec
import LangGraph.Checkpoint.Sqlite.OperationsSpec qualified as SqliteOperationsSpec
import LangGraph.Checkpoint.Sqlite.SchemaSpec qualified as SchemaSpec
import LangGraph.Checkpoint.Serde.AllowlistSpec qualified as AllowlistSpec
import LangGraph.Checkpoint.Serde.EncryptedSpec qualified as EncryptedSpec
import LangGraph.Checkpoint.Serde.EventHooksSpec qualified as EventHooksSpec
import LangGraph.Checkpoint.Serde.SerdeSpec qualified as SerdeSpec
import LangGraph.ConcurrencySpec qualified as ConcurrencySpec
import LangGraph.ErrorsSpec qualified as ErrorsSpec
import LangGraph.FuncSpec qualified as FuncSpec
import LangGraph.Graph.BranchSpec qualified as GraphBranchSpec
import LangGraph.Interrupt.InterruptSpec qualified as InterruptSpec
import LangGraph.LicenseSpec qualified as LicenseSpec
import LangGraph.Managed.BaseSpec qualified as ManagedBaseSpec
import LangGraph.Managed.IsLastStepSpec qualified as ManagedIsLastStepSpec
import LangGraph.Pregel.CallSpec qualified as PregelCallSpec
import LangGraph.Pregel.ConstantsSpec qualified as PregelConstantsSpec
import LangGraph.Pregel.DebugSpec qualified as PregelDebugSpec
import LangGraph.Pregel.InterruptSpec qualified as PregelInterruptSpec
import LangGraph.Pregel.ReplaySpec qualified as PregelReplaySpec
import LangGraph.Pregel.SubgraphSpec qualified as PregelSubgraphSpec
import LangGraph.Pregel.TaskStatusSpec qualified as PregelTaskStatusSpec
import LangGraph.Pregel.ExecutorSpec qualified as PregelExecutorSpec
import LangGraph.Pregel.AlgoSpec qualified as PregelAlgoSpec
import LangGraph.Pregel.FailureSpec qualified as PregelFailureSpec
import LangGraph.Pregel.GraphSpec qualified as PregelGraphSpec
import LangGraph.Pregel.IOSpec qualified as PregelIOSpec
import LangGraph.Pregel.LicenseSpec qualified as PregelLicenseSpec
import LangGraph.Pregel.LoopSpec qualified as PregelLoopSpec
import LangGraph.Pregel.NodeIOIntegrationSpec qualified as NodeIOIntegrationSpec
import LangGraph.Pregel.NodeSpec qualified as PregelNodeSpec
import LangGraph.Pregel.ReadSpec qualified as PregelReadSpec
import LangGraph.Pregel.RunnerSpec qualified as PregelRunnerSpec
import LangGraph.Pregel.TimeoutSpec qualified as PregelTimeoutSpec
import LangGraph.Pregel.ValidateSpec qualified as PregelValidateSpec
import LangGraph.Pregel.WriteSpec qualified as PregelWriteSpec
import LangGraph.Retry.RetrySpec qualified as RetrySpec
import LangGraph.ScratchpadSpec qualified as ScratchpadSpec
import LangGraph.Stream.MuxSpec qualified as StreamMuxSpec
import LangGraph.Stream.LifecycleSpec qualified as LifecycleSpec
import LangGraph.Prebuilt.ToolCallSpec qualified as ToolCallSpec
import LangGraph.Stream.TransformersSpec qualified as StreamTransformersSpec
import LangGraph.StreamSpec qualified as LangGraphStreamSpec
import LangGraph.Stream.ChannelSpec qualified as StreamChannelSpec
import LangGraph.Stream.RunSpec qualified as StreamRunSpec
import LangGraph.Stream.SourceSpec qualified as StreamSourceSpec
import LangGraph.Stream.TypesSpec qualified as LangGraphStreamTypesSpec
import LangGraph.Store.BaseStoreSpec qualified as BaseStoreSpec
import LangGraph.Store.EmbedSpec qualified as EmbedSpec
import LangGraph.Store.FilterSpec qualified as FilterSpec
import LangGraph.Store.LicenseSpec qualified as StoreLicenseSpec
import LangGraph.Store.MemoryStoreSpec qualified as MemoryStoreSpec
import LangGraph.Store.SqliteSchemaSpec qualified as SqliteSchemaSpec
import LangGraph.Store.SqliteStoreSpec qualified as SqliteStoreSpec
import LangGraph.Store.StoreInterfaceSpec qualified as StoreInterfaceSpec
import LangGraph.Types.ConfigSpec qualified as ConfigSpec
import LangGraph.Types.LicenseSpec qualified as TypesLicenseSpec
import LangGraph.Types.TypesSpec qualified as LangGraphTypesSpec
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
import LangChain.Core.Runnables.CallbacksSpec qualified as RunnablesCallbacksSpec
import LangChain.Core.Runnables.FallbacksSpec qualified as RunnablesFallbacksSpec
import LangChain.Core.Runnables.GraphSpec qualified as RunnablesGraphSpec
import LangChain.Core.Runnables.HistorySpec qualified as RunnablesHistorySpec
import LangChain.Core.Runnables.IterSpec qualified as RunnablesIterSpec
import LangChain.Core.Runnables.LicenseSpec qualified as RunnablesLicenseSpec
import LangChain.Core.Runnables.ListenersSpec qualified as RunnablesListenersSpec
import LangChain.Core.Runnables.MermaidSpec qualified as RunnablesMermaidSpec
import LangChain.Core.Runnables.PassthroughSpec qualified as RunnablesPassthroughSpec
import LangChain.Core.Runnables.RetrySpec qualified as RunnablesRetrySpec
import LangChain.Core.Runnables.RunnablesSpec qualified as RunnablesSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  CallbacksAgentsSpec.spec
  CallbacksBaseSpec.spec
  CallbacksConfigSpec.spec
  CallbacksFakeModelsSpec.spec
  CallbacksFileSpec.spec
  CallbacksInputSpec.spec
  CallbacksLicenseSpec.spec
  CallbacksManagerSpec.spec
  CallbacksReExportSpec.spec
  CallbacksRetrySpec.spec
  CallbacksRootListenersSpec.spec
  CallbacksStdOutSpec.spec
  CallbacksStreamingStdOutSpec.spec
  CachesSpec.spec
  EmbeddingsLicenseSpec.spec
  EmbeddingsSpec.spec
  EmbeddingsFakeSpec.spec
  EmbeddingsUtilsSpec.spec
  EmbeddingsInMemorySpec.spec
  GlobalsSpec.spec
  LanguageModelsBaseSpec.spec
  LanguageModelsChatModelsSpec.spec
  LanguageModelsFakeSpec.spec
  LanguageModelsModelProfileSpec.spec
  LanguageModelsStructuredSpec.spec
  LanguageModelsSpec.spec
  LoadSpec.spec
  MessagesAISpec.spec
  MessagesBaseSpec.spec
  MessagesChatSpec.spec
  MessagesContentSpec.spec
  BedrockConverseSpec.spec
  GoogleGenAISpec.spec
  GroqSpec.spec
  LangChainV0Spec.spec
  NormalizeSpec.spec
  OpenAISpec.spec
  RegistrySpec.spec
  ContentAbsenceSpec.spec
  MessagesFunctionSpec.spec
  MessagesHumanSpec.spec
  MessagesLicenseSpec.spec
  MessagesMergeSpec.spec
  MessagesModifierSpec.spec
  MessagesNotificationSpec.spec
  MessagesSystemSpec.spec
  MessagesToolSpec.spec
  MessagesTypesSpec.spec
  MessagesUsageSpec.spec
  MessagesUtilsSpec.spec
  OutputsSpec.spec
  RateLimitersSpec.spec
  TracersSpec.spec
  ToolsBaseSpec.spec
  ToolsConvertSpec.spec
  ToolsLicenseSpec.spec
  ToolsRenderSpec.spec
  ToolsSimpleSpec.spec
  ToolsStructuredSpec.spec
  ToolsSpec.spec
  FunctionCallingSpec.spec
  JsonSchemaSpec.spec
  BridgeSpec.spec
  FinishSpec.spec
  GatewaySpec.spec
  StreamLicenseSpec.spec
  StreamTypesSpec.spec
  StreamModelSpec.spec
  StreamUmbrellaSpec.spec
  StreamSpec.spec
  LifecycleSpec.spec
  CacheKeySpec.spec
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
  SqliteConcurrencySpec.spec
  SqliteConformanceSpec.spec
  SqliteDeltaSpec.spec
  SqliteListSpec.spec
  SqliteOperationsSpec.spec
  SchemaSpec.spec
  AllowlistSpec.spec
  EncryptedSpec.spec
  EventHooksSpec.spec
  SerdeSpec.spec
  AnyValueSpec.spec
  ChannelsBaseSpec.spec
  BinaryOperatorAggregateSpec.spec
  CheckpointSpec.spec
  DeclareSpec.spec
  DeltaSpec.spec
  EphemeralValueSpec.spec
  LastValueSpec.spec
  ChannelsLicenseSpec.spec
  NamedBarrierValueSpec.spec
  TopicSpec.spec
  UntrackedValueSpec.spec
  ConcurrencySpec.spec
  ErrorsSpec.spec
  FuncSpec.spec
  GraphBranchSpec.spec
  InterruptSpec.spec
  LicenseSpec.spec
  ManagedBaseSpec.spec
  ManagedIsLastStepSpec.spec
  PregelCallSpec.spec
  PregelExecutorSpec.spec
  PregelIOSpec.spec
  PregelAlgoSpec.spec
  PregelGraphSpec.spec
  PregelLicenseSpec.spec
  PregelLoopSpec.spec
  PregelFailureSpec.spec
  NodeIOIntegrationSpec.spec
  PregelNodeSpec.spec
  PregelReadSpec.spec
  PregelRunnerSpec.spec
  PregelTimeoutSpec.spec
  PregelValidateSpec.spec
  PregelWriteSpec.spec
  PregelConstantsSpec.spec
  PregelDebugSpec.spec
  PregelInterruptSpec.spec
  PregelReplaySpec.spec
  PregelSubgraphSpec.spec
  PregelTaskStatusSpec.spec
  RetrySpec.spec
  ScratchpadSpec.spec
  StreamMuxSpec.spec
  StreamTransformersSpec.spec
  LangGraphStreamSpec.spec
  StreamChannelSpec.spec
  StreamRunSpec.spec
  StreamSourceSpec.spec
  LangGraphStreamTypesSpec.spec
  ToolCallSpec.spec
  BaseStoreSpec.spec
  EmbedSpec.spec
  FilterSpec.spec
  StoreLicenseSpec.spec
  MemoryStoreSpec.spec
  SqliteSchemaSpec.spec
  SqliteStoreSpec.spec
  StoreInterfaceSpec.spec
  ConfigSpec.spec
  TypesLicenseSpec.spec
  LangGraphTypesSpec.spec
  ClientSpec.spec
  IntegrationSpec.spec
  JsonSpec.spec
  SseSpec.spec
  JsonRpcSpec.spec
  BedrockConverseSpec.spec
  ServerSpec.spec
  TaskStoreSpec.spec
  TypesSpec.spec
  RunnablesAsciiSpec.spec
  RunnablesBranchRouterSpec.spec
  RunnablesCallbacksSpec.spec
  RunnablesFallbacksSpec.spec
  RunnablesGraphSpec.spec
  RunnablesHistorySpec.spec
  RunnablesIterSpec.spec
  RunnablesLicenseSpec.spec
  RunnablesListenersSpec.spec
  RunnablesMermaidSpec.spec
  RunnablesPassthroughSpec.spec
  RunnablesRetrySpec.spec
  RunnablesSpec.spec
