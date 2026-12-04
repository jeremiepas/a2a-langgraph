module Main (main) where

import LangGraph.Checkpoint.Conformance.TestUtilsSpec qualified as TestUtilsSpec
import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  ConformanceSpec.spec
  TestUtilsSpec.spec
