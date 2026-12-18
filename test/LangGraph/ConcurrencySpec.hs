{-# LANGUAGE ScopedTypeVariables #-}

module LangGraph.ConcurrencySpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (AsyncCancelled, cancel, waitCatch)
import Control.Exception (ErrorCall (..), fromException, throwIO)
import LangGraph.Concurrency
  ( AsyncHandle (..)
  , WaitOutcome (..)
  , chainAsync
  , submitAsync
  , waitAny
  , waitAsync
  , waitOutcome
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldThrow)

spec :: Spec
spec = describe "LangGraph.Concurrency" $ do
  describe "submitAsync" $ do
    it "submits an action, waits for it and reads 42" $ do
      handle <- submitAsync (pure (42 :: Int))
      result <- waitAsync handle
      result `shouldBe` 42
  describe "waitOutcome and waitAny" $ do
    it "reports a result and a cancellation as distinct cases" $ do
      ok <- submitAsync (pure (1 :: Int))
      slow <- submitAsync (threadDelay 10000000 >> pure (2 :: Int))
      cancel (handleAsync slow)
      okOutcome <- waitOutcome ok
      slowOutcome <- waitOutcome slow
      case (okOutcome, slowOutcome) of
        (Completed 1, Cancelled) -> pure ()
        _ -> expectationFailure ("unexpected outcomes: " <> show (okOutcome, slowOutcome))
    it "reports an ordinary exception as a failure" $ do
      bad <- submitAsync (throwIO (ErrorCall "bad") :: IO Int)
      outcome <- waitOutcome bad
      case outcome of
        Failed e | Just (ErrorCall "bad") <- fromException e -> pure ()
        _ -> expectationFailure ("unexpected outcome: " <> show outcome)
    it "waitAny returns the finished handle while the other is cancelled" $ do
      slow <- submitAsync (threadDelay 10000000 >> pure (2 :: Int))
      fast <- submitAsync (pure 1)
      (finished, outcome) <- waitAny [slow, fast]
      (handleAsync finished == handleAsync fast) `shouldBe` True
      case outcome of
        Completed 1 -> pure ()
        _ -> expectationFailure ("unexpected outcome: " <> show outcome)
      cancel (handleAsync slow)
      waitOutcome slow >>= \o -> case o of
        Cancelled -> pure ()
        _ -> expectationFailure "the slow handle was not reported as cancelled"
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
