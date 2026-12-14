-- | Tests for the retry of a runnable.
module LangChain.Core.Runnables.RetrySpec (spec) where

import Control.Exception (fromException, throwIO, try)
import Data.Aeson (Value)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import Test.Hspec hiding (parallel)
import Test.QuickCheck (NonNegative (..), Positive (..), ioProperty, property, (===))

-- | Settings that retry only a 'ValueError', with the given maximum of
-- attempts and no wait between attempts.
valueErrorOnly :: Int -> RetrySettings
valueErrorOnly attempts =
  defaultRetrySettings
    { retryOnFailure = isValueError
    , retryMaxAttempts = attempts
    , retryWaitExponential = False
    }

-- | A runnable that counts its calls and raises the given failure on every
-- call.
alwaysFailing :: IORef Int -> IO Int -> ValueRunnable
alwaysFailing calls failure =
  intLambdaIO "always_failing" (\_ -> atomicModifyIORef' calls (\n -> (n + 1, ())) >> failure)

-- | A runnable that fails with a 'ValueError' on its first @failures@ calls
-- for an input and then returns the input.
flaky :: IORef (Map.Map Int Int) -> Int -> ValueRunnable
flaky calls failures =
  intLambdaIO "flaky" $ \x -> do
    count <- atomicModifyIORef' calls (\seen -> let n = Map.findWithDefault 0 x seen + 1 in (Map.insert x n seen, n))
    if count <= failures then throwIO (ValueError "not yet") else pure x

spec :: Spec
spec = describe "withRetry" $ do
  it "retries a matching ValueError twice and then raises it" $ do
    calls <- newIORef 0
    let retried = withRetry (valueErrorOnly 2) (alwaysFailing calls (throwIO (ValueError "always")))
    invoke retried (number 1) Nothing `shouldThrow` (== ValueError "always")
    readIORef calls `shouldReturn` 2
  it "does not retry a RuntimeError under a ValueError-only setting" $ do
    calls <- newIORef 0
    let retried = withRetry (valueErrorOnly 2) (alwaysFailing calls (throwIO (RuntimeError "once")))
    invoke retried (number 1) Nothing `shouldThrow` (== RuntimeError "once")
    readIORef calls `shouldReturn` 1
  it "returns the output of the attempt that succeeds" $ do
    calls <- newIORef Map.empty
    invoke (withRetry (valueErrorOnly 3) (flaky calls 2)) (number 7) Nothing `shouldReturn` number 7
    readIORef calls `shouldReturn` Map.fromList [(7, 3)]
  it "retries only the failing inputs of a batch and keeps their positions" $ do
    calls <- newIORef Map.empty
    let onlyTwo = intLambdaIO "only_two" $ \x -> do
          count <- atomicModifyIORef' calls (\seen -> let n = Map.findWithDefault 0 x seen + 1 in (Map.insert x n seen, n))
          if x == 2 && count == 1 then throwIO (ValueError "first call on 2") else pure x
    batch (withRetry (valueErrorOnly 3) onlyTwo) (map number [1, 2, 3]) Nothing `shouldReturn` map number [1, 2, 3]
    readIORef calls `shouldReturn` (Map.fromList [(1, 1), (2, 2), (3, 1)] :: Map.Map Int Int)
  it "keeps an exhausted failure in its position when it returns errors" $ do
    calls <- newIORef Map.empty
    let failOnTwo = intLambdaIO "fail_on_two" $ \x -> do
          _ <- atomicModifyIORef' calls (\seen -> (Map.insertWith (+) x 1 seen, ()))
          if x == 2 then throwIO (ValueError "always on 2") else pure x
    results <- batchResults (withRetry (valueErrorOnly 2) failOnTwo) (map number [1, 2, 3]) Nothing
    length results `shouldBe` 3
    case results of
      [BatchOk a, BatchFailed b, BatchOk c] -> do
        (a, c) `shouldBe` (number 1, number 3)
        fromException b `shouldBe` Just (ValueError "always on 2")
      _ -> expectationFailure ("unexpected results: " <> show results)
    readIORef calls `shouldReturn` (Map.fromList [(1, 1), (2, 2), (3, 1)] :: Map.Map Int Int)
  it "makes min(failures + 1, attempts) calls" $
    property $ \(NonNegative failures) (Positive attempts) -> ioProperty $ do
      calls <- newIORef Map.empty
      let retried = withRetry (valueErrorOnly (min 6 attempts)) (flaky calls (min 6 failures))
          bounded = min 6 attempts
      _ <- try (invoke retried (number 0) Nothing) :: IO (Either ValueError Value)
      made <- Map.findWithDefault 0 0 <$> readIORef calls
      pure (made === min (min 6 failures + 1) bounded)
