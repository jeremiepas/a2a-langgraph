module Main (main) where

import qualified LangGraph.Checkpoint.BaseSpec as BaseSpec
import qualified LangGraph.Checkpoint.IdSpec as IdSpec
import qualified LangGraph.Checkpoint.MemorySpec as MemorySpec
import qualified LangGraph.Checkpoint.PutWritesSpec as PutWritesSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  BaseSpec.spec
  IdSpec.spec
  MemorySpec.spec
  PutWritesSpec.spec
