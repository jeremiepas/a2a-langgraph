module LangGraph.Pregel.GraphSpec (spec) where

import LangGraph.Pregel.Graph (RunStart (..), selectRunStart)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the compiled graph module.
spec :: Spec
spec = describe "LangGraph.Pregel.Graph" $ do
  describe "RunStart" $ do
    it "selects the empty start when the thread has no checkpoint" $ do
      selectRunStart False False False `shouldBe` StartEmpty
      selectRunStart False True True `shouldBe` StartEmpty
    it "selects the replay start when a checkpoint identifier is addressed" $ do
      selectRunStart True True False `shouldBe` StartReplay
      selectRunStart True True True `shouldBe` StartReplay
    it "selects the resume start when the input is absent, a command or a repeated run" $
      selectRunStart True False True `shouldBe` StartResume
    it "selects the fresh start when a checkpoint exists and the input is new" $
      selectRunStart True False False `shouldBe` StartFresh
