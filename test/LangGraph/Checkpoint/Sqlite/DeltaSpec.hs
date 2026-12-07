module LangGraph.Checkpoint.Sqlite.DeltaSpec (spec) where

import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import LangGraph.Checkpoint.Sqlite.Delta (stage2Sql)

spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite.Delta" $ do
  it "selects task_path when the writes table has the column" $ do
    let sql = stage2Sql [2] True
    sql `shouldSatisfy` T.isInfixOf "type, value, task_path FROM writes"
    sql `shouldSatisfy` T.isInfixOf "checkpoint_id IN (?,?)"

  it "selects the empty string in place of an absent task_path" $ do
    let sql = stage2Sql [1] False
    sql `shouldSatisfy` T.isInfixOf "type, value, '' FROM writes"
    sql `shouldSatisfy` (not . T.isInfixOf "task_path")

  it "emits one branch per non-empty chain and no statement without one" $ do
    let sql = stage2Sql [1, 3] True
    length (T.splitOn "UNION ALL" sql) `shouldBe` 2
    stage2Sql [] True `shouldBe` ""
    stage2Sql [0] True `shouldBe` ""
