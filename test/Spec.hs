module Main (main) where

import qualified LangGraph.Checkpoint.BaseSpec as BaseSpec
import qualified LangGraph.Checkpoint.DeltaFixtures as DeltaFixtures
import qualified LangGraph.Checkpoint.DeltaHistorySpec as DeltaHistorySpec
import qualified LangGraph.Checkpoint.IdSpec as IdSpec
import qualified LangGraph.Checkpoint.MemorySpec as MemorySpec
import qualified LangGraph.Checkpoint.PutWritesSpec as PutWritesSpec
import qualified LangGraph.Store.BaseStoreSpec as BaseStoreSpec
import qualified LangGraph.Store.EmbedSpec as EmbedSpec
import qualified LangGraph.Store.FilterSpec as FilterSpec
import qualified LangGraph.Store.LicenseSpec as LicenseSpec
import qualified LangGraph.Store.MemoryStoreSpec as MemoryStoreSpec
import qualified LangGraph.Store.SqliteSchemaSpec as SqliteSchemaSpec
import qualified LangGraph.Store.SqliteStoreSpec as SqliteStoreSpec
import qualified LangGraph.Store.StoreInterfaceSpec as StoreInterfaceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  BaseSpec.spec
  DeltaFixtures.spec
  DeltaHistorySpec.spec
  IdSpec.spec
  MemorySpec.spec
  PutWritesSpec.spec
  BaseStoreSpec.spec
  EmbedSpec.spec
  FilterSpec.spec
  MemoryStoreSpec.spec
  SqliteSchemaSpec.spec
  SqliteStoreSpec.spec
  StoreInterfaceSpec.spec
  LicenseSpec.spec
