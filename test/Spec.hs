module Main (main) where

import LangGraph.Checkpoint.ConformanceSpec qualified as ConformanceSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec ConformanceSpec.spec
