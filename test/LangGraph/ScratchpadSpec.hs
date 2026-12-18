module LangGraph.ScratchpadSpec (spec) where

import Data.Aeson qualified as Aeson
import LangGraph.Scratchpad
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Scratchpad" $ do
  it "counts calls 0,1,2 and interrupts 0,1" $ do
    pad <- newScratchpad 4 5 [Aeson.String "a"]
    scratchpadStep pad `shouldBe` 4
    scratchpadStop pad `shouldBe` 5
    scratchpadResume pad `shouldBe` [Aeson.String "a"]
    calls <- sequence [nextCall pad, nextCall pad, nextCall pad]
    calls `shouldBe` [0, 1, 2]
    interrupts <- sequence [nextInterrupt pad, nextInterrupt pad]
    interrupts `shouldBe` [0, 1]

  it "counts subgraph calls apart from calls" $ do
    pad <- newScratchpad 0 1 []
    _ <- nextCall pad
    first <- nextSubgraph pad
    second <- nextSubgraph pad
    (first, second) `shouldBe` (0, 1)
