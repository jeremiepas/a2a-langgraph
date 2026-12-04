module Main (main) where

import qualified LangGraph.Checkpoint.IdSpec as IdSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec IdSpec.spec
