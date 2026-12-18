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

  it "consumes resume values in order" $ do
    pad <- newScratchpad 0 1 [Aeson.String "a", Aeson.String "b"]
    let def = Aeson.String "default"
    reads' <- sequence [getNullResume def pad, getNullResume def pad, getNullResume def pad]
    reads' `shouldBe` [Aeson.String "a", Aeson.String "b", def]
    scratchpadResume pad `shouldBe` [Aeson.String "a", Aeson.String "b"]

  it "gives a child its own counters and lets it consume the parent's resume value" $ do
    parent <- newScratchpad 2 5 [Aeson.String "a"]
    _ <- nextCall parent
    _ <- nextCall parent
    child <- newTaskScratchpad parent
    scratchpadResume child `shouldBe` []
    (scratchpadStep child, scratchpadStop child) `shouldBe` (2, 5)
    nextCall child >>= (`shouldBe` 0)
    nextCall parent >>= (`shouldBe` 2)
    let def = Aeson.String "default"
    getNullResume def child >>= (`shouldBe` Aeson.String "a")
    getNullResume def child >>= (`shouldBe` def)
    getNullResume def parent >>= (`shouldBe` def)

  it "returns the default on an empty resume list" $ do
    pad <- newScratchpad 0 1 []
    getNullResume Aeson.Null pad >>= (`shouldBe` Aeson.Null)
