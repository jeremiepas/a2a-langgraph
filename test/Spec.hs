module Main (main) where

import qualified LangGraph.Checkpoint.BaseSpec as BaseSpec
import qualified LangGraph.Checkpoint.DeltaFixtures as DeltaFixtures
import qualified LangGraph.Checkpoint.DeltaHistorySpec as DeltaHistorySpec
import qualified LangGraph.Checkpoint.IdSpec as IdSpec
import qualified LangGraph.Checkpoint.MemorySpec as MemorySpec
import qualified LangGraph.Checkpoint.PutWritesSpec as PutWritesSpec
import qualified Network.A2A.ClientSpec as ClientSpec
import qualified Network.A2A.IntegrationSpec as IntegrationSpec
import qualified Network.A2A.Internal.JsonSpec as JsonSpec
import qualified Network.A2A.Internal.SseSpec as SseSpec
import qualified Network.A2A.JsonRpcSpec as JsonRpcSpec
import qualified Network.A2A.ServerSpec as ServerSpec
import qualified Network.A2A.TaskStoreSpec as TaskStoreSpec
import qualified Network.A2A.TypesSpec as TypesSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  BaseSpec.spec
  DeltaFixtures.spec
  DeltaHistorySpec.spec
  IdSpec.spec
  MemorySpec.spec
  PutWritesSpec.spec
  ClientSpec.spec
  IntegrationSpec.spec
  JsonSpec.spec
  SseSpec.spec
  JsonRpcSpec.spec
  ServerSpec.spec
  TaskStoreSpec.spec
  TypesSpec.spec
