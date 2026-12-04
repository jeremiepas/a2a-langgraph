module Main (main) where

import qualified LangGraph.Checkpoint.BaseSpec as BaseSpec
import qualified LangGraph.Checkpoint.IdSpec as IdSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  BaseSpec.spec
  IdSpec.spec
