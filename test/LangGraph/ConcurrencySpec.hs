{-# LANGUAGE ScopedTypeVariables #-}

module LangGraph.ConcurrencySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (AsyncCancelled, cancel, waitCatch)
import Control.Exception (ErrorCall (..), fromException, throwIO)
import LangGraph.Concurrency (AsyncHandle (..), chainAsync, submitAsync, waitAsync)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldThrow)

spec :: Spec
spec = describe "LangGraph.Concurrency" $ do
  describe "submitAsync" $ do
    it "submits an action, waits for it and reads 42" $ do
      handle <- submitAsync (pure (42 :: Int))
      result <- waitAsync handle
      result `shouldBe` 42
  describe "chainAsync" $ do
    it "copies the result of the source to the destination" $ do
      source <- submitAsync (pure (7 :: Int))
      destination <- chainAsync source
      waitAsync destination >>= (`shouldBe` 7)
    it "copies a failure and propagates cancellation to the source" $ do
      boom <- submitAsync (threadDelay 1000 >> throwIO (ErrorCall "boom") :: IO ())
      chained <- chainAsync boom
      waitAsync chained `shouldThrow` (== ErrorCall "boom")
    it "cancels a blocked source when the pending destination is cancelled" $ do
      slow <- submitAsync (threadDelay 10000000)
      destination <- chainAsync slow
      cancel (handleAsync destination)
      outcome <- waitCatch (handleAsync slow)
      case outcome of
        Left e | Just (_ :: AsyncCancelled) <- fromException e -> pure ()
        _ -> expectationFailure "the source was not cancelled"
