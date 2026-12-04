module Main (main) where

import LangGraph.Checkpoint.Conformance.Spec.PutSpec qualified as PutSpec
import LangGraph.Checkpoint.Conformance.Spec.PutWritesSpec qualified as PutWritesSpec
import LangGraph.Checkpoint.Conformance.TestUtilsSpec qualified as TestUtilsSpec
import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  ConformanceSpec.spec
  PutSpec.spec
  PutWritesSpec.spec
  TestUtilsSpec.spec
