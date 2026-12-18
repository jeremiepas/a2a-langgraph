{-# LANGUAGE ScopedTypeVariables #-}

module LangGraph.Pregel.ExecutorSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (AsyncCancelled)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (ErrorCall (..), catch, throwIO)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import LangGraph.Pregel.Executor (SubmitFlags (..), withBackgroundExecutor, withBackgroundExecutorLimit)
import LangGraph.Types (GraphError (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldThrow)

spec :: Spec
spec = describe "LangGraph.Pregel.Executor" $ do
  describe "withBackgroundExecutor" $ do
    it "cancels flagged tasks on exit and re-raises the failure" $ do
      started <- newEmptyMVar
      cancelled <- newEmptyMVar
      let long =
            (putMVar started () >> threadDelay 10000000)
              `catch` \(e :: AsyncCancelled) -> putMVar cancelled () >> throwIO e
      withBackgroundExecutor
        ( \submit -> do
            _ <- submit (SubmitFlags True False) long
            readMVar started
            _ <- submit (SubmitFlags False True) (throwIO (ErrorCall "boom") :: IO ())
            pure ()
        )
        `shouldThrow` (== ErrorCall "boom")
      readMVar cancelled `shouldReturn` ()
    it "raises the body failure, not the task failure" $ do
      withBackgroundExecutor
        ( \submit -> do
            h <- submit (SubmitFlags False True) (throwIO (ErrorCall "task") :: IO ())
            threadDelay 1000
            _ <- pure h
            throwIO (ErrorCall "body") :: IO ()
        )
        `shouldThrow` (== ErrorCall "body")
    it "does not report a cancelled task as a failure" $ do
      started <- newEmptyMVar
      r <-
        withBackgroundExecutor
          ( \submit -> do
              _ <- submit (SubmitFlags True True) (putMVar started () >> threadDelay 10000000)
              readMVar started
              pure (5 :: Int)
          )
      r `shouldBe` 5
    it "does not re-raise an interrupt" $ do
      r <-
        withBackgroundExecutor
          ( \submit -> do
              h <- submit (SubmitFlags False True) (throwIO (GraphInterrupt []) :: IO ())
              _ <- pure h
              threadDelay 1000
              pure (1 :: Int)
          )
      r `shouldBe` 1
    it "exits normally when one task interrupts and another is cancelled" $ do
      started <- newEmptyMVar
      r <-
        withBackgroundExecutor
          ( \submit -> do
              _ <- submit (SubmitFlags True True) (putMVar started () >> threadDelay 10000000)
              _ <- submit (SubmitFlags False True) (throwIO (GraphInterrupt []) :: IO ())
              readMVar started
              pure (3 :: Int)
          )
      r `shouldBe` 3
    it "runs no more than two actions at once under a limit of two" $ do
      running <- newIORef (0 :: Int)
      peak <- newIORef (0 :: Int)
      let action = do
            n <- atomicModifyIORef' running (\c -> (c + 1, c + 1))
            atomicModifyIORef' peak (\p -> (max p n, ()))
            threadDelay 20000
            atomicModifyIORef' running (\c -> (c - 1, ()))
      withBackgroundExecutorLimit
        (Just 2)
        (\submit -> mapM_ (\_ -> submit (SubmitFlags False True) action) [1 .. 6 :: Int])
      readIORef peak `shouldReturn` 2
      readIORef running `shouldReturn` 0
    it "does not re-raise a failure of an unflagged task" $ do
      r <-
        withBackgroundExecutor
          ( \submit -> do
              _ <- submit (SubmitFlags False False) (throwIO (ErrorCall "quiet") :: IO ())
              pure (2 :: Int)
          )
      r `shouldBe` 2
