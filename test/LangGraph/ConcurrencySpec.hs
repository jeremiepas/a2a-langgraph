module LangGraph.ConcurrencySpec (spec) where

import LangGraph.Concurrency (submitAsync, waitAsync)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Concurrency" $ do
  describe "submitAsync" $ do
    it "submits an action, waits for it and reads 42" $ do
      handle <- submitAsync (pure (42 :: Int))
      result <- waitAsync handle
      result `shouldBe` 42
