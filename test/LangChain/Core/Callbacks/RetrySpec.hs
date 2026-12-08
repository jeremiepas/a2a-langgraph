module LangChain.Core.Callbacks.RetrySpec (spec) where

import Control.Exception (Exception, SomeException, fromException, throwIO, try)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackManager (managerTags)
  , RunId (..)
  )
import LangChain.Core.Callbacks.Manager
  ( RunManager (..)
  , childManager
  )
import LangChain.Core.Callbacks.Retry
  ( ExponentialJitter (..)
  , RetrySettings (..)
  , defaultExponentialJitter
  , defaultRetrySettings
  , retryAttemptTag
  , retryBatch
  , retryCall
  , retryDelayFor
  , retryDelayForWithDraw
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )

-- | The tests of the retry of a call: the accepted and refused failures of
-- @test_retrying@ and @test_retrying_with_predicate@, the default of three
-- attempts with a predicate that accepts every failure, the attempt tag from
-- the second attempt on, and the batch retry that keeps only the failed inputs
-- and the result order.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Retry" $ do
  describe "retryDelayFor" $ do
    it "returns 1, 2 and 4 seconds for attempts 1, 2 and 3 with base 2 and no jitter" $ do
      let jitter = defaultExponentialJitter {jitterBase = 2, jitterAmount = 0}
          settings = defaultRetrySettings {retryJitter = Just jitter}
      delays <- traverse (retryDelayFor settings) [1, 2, 3]
      delays `shouldBe` [1, 2, 4]

    it "caps the wait at the maximum" $ do
      let jitter =
            defaultExponentialJitter
              { jitterBase = 2
              , jitterMax = 3
              , jitterAmount = 0
              }
          settings = defaultRetrySettings {retryJitter = Just jitter}
      delay <- retryDelayFor settings 3
      delay `shouldBe` 3

    it "adds the fixed draw of the test hook to the exponential wait" $ do
      let jitter = defaultExponentialJitter {jitterBase = 2, jitterAmount = 0.5}
          settings = defaultRetrySettings {retryJitter = Just jitter}
      delay <- retryDelayForWithDraw (const (pure 0.25)) settings 2
      delay `shouldBe` 2.25

  describe "retryCall" $ do
    it "retries ValueError twice and lets RuntimeError through once" $ do
      acceptedCount <- newIORef (0 :: Int)
      let acceptedSettings =
            defaultRetrySettings
              { retryOnFailure = acceptsAcceptedFailure
              , retryMaxAttempts = 2
              , retryWaitExponential = False
              }
          acceptedAction _ = do
            modifyIORef' acceptedCount (+ 1)
            throwIO (AcceptedFailure "x is 1")
      acceptedOutcome <-
        (try (retryCall acceptedSettings acceptedAction) :: IO (Either SomeException ()))
      readIORef acceptedCount `shouldReturn` 2
      either fromException (const Nothing) acceptedOutcome
        `shouldBe` Just (AcceptedFailure "x is 1")

      refusedCount <- newIORef (0 :: Int)
      let refusedAction _ = do
            modifyIORef' refusedCount (+ 1)
            throwIO (RefusedFailure "x is 2")
      refusedOutcome <-
        (try (retryCall acceptedSettings refusedAction) :: IO (Either SomeException ()))
      readIORef refusedCount `shouldReturn` 1
      either fromException (const Nothing) refusedOutcome
        `shouldBe` Just (RefusedFailure "x is 2")

    it "reproduces the predicate retry with an IORef counter" $ do
      acceptedCount <- newIORef (0 :: Int)
      let settings =
            defaultRetrySettings
              { retryOnFailure =
                  \failure ->
                    isJust (fromException failure :: Maybe AcceptedFailure)
              , retryMaxAttempts = 2
              , retryWaitExponential = False
              }
          acceptedAction _ = do
            modifyIORef' acceptedCount (+ 1)
            throwIO (AcceptedFailure "x is 1")
      outcome <-
        (try (retryCall settings acceptedAction) :: IO (Either SomeException ()))
      readIORef acceptedCount `shouldReturn` 2
      either fromException (const Nothing) outcome
        `shouldBe` Just (AcceptedFailure "x is 1")

    it "defaults to three attempts and accepts every failure" $ do
      countRef <- newIORef (0 :: Int)
      let settings = defaultRetrySettings {retryWaitExponential = False}
          action _ = do
            modifyIORef' countRef (+ 1)
            throwIO (AcceptedFailure "always")
      outcome <-
        (try (retryCall settings action) :: IO (Either SomeException ()))
      readIORef countRef `shouldReturn` 3
      either fromException (const Nothing) outcome
        `shouldBe` Just (AcceptedFailure "always")

    it "puts retry:attempt:2 on the second attempt and keeps the first attempt's tags" $ do
      tagsRef <- newIORef []
      let run = sampleRun
            { runManagerTags = ["alpha"]
            , runManagerInheritableTags = ["alpha"]
            }
          settings =
            defaultRetrySettings
              { retryMaxAttempts = 2
              , retryWaitExponential = False
              }
          action attempt = do
            let attemptManager = childManager run (retryAttemptTag attempt)
            modifyIORef' tagsRef (managerTags attemptManager :)
            if attempt == 1
              then throwIO (AcceptedFailure "first")
              else pure ()
      retryCall settings action
      attempts <- reverse <$> readIORef tagsRef
      attempts `shouldBe` [["alpha"], ["alpha", "retry:attempt:2"]]

  describe "retryBatch" $ do
    it "retries only input 1 of the batch [1, 2, 0] and preserves the result order" $ do
      oneCount <- newIORef (0 :: Int)
      twoCount <- newIORef (0 :: Int)
      zeroCount <- newIORef (0 :: Int)
      let settings =
            defaultRetrySettings
              { retryOnFailure = acceptsAcceptedFailure
              , retryMaxAttempts = 2
              , retryWaitExponential = False
              }
          actions =
            [ do
                modifyIORef' oneCount (+ 1)
                throwIO (AcceptedFailure "x is 1")
            , do
                modifyIORef' twoCount (+ 1)
                throwIO (RefusedFailure "x is 2")
            , do
                modifyIORef' zeroCount (+ 1)
                pure (0 :: Int)
            ]
      outcomes <- retryBatch settings actions
      readIORef oneCount `shouldReturn` 2
      readIORef twoCount `shouldReturn` 1
      readIORef zeroCount `shouldReturn` 1
      outcomes `shouldSatisfy` \case
        [Left oneFailure, Left twoFailure, Right zero] ->
          (fromException oneFailure :: Maybe AcceptedFailure)
            == Just (AcceptedFailure "x is 1")
            && (fromException twoFailure :: Maybe RefusedFailure)
              == Just (RefusedFailure "x is 2")
            && zero == 0
        _ -> False

    it "reproduces test_retry_batch_preserves_order with [0, 1, 2]" $ do
      firstFail <- newIORef (True :: Bool)
      countRef <- newIORef (0 :: Int)
      let settings =
            defaultRetrySettings
              { retryOnFailure = acceptsAcceptedFailure
              , retryMaxAttempts = 2
              , retryWaitExponential = False
              }
          action :: Int -> IO Int
          action input = do
            modifyIORef' countRef (+ 1)
            shouldFail <- readIORef firstFail
            if input == 1 && shouldFail
              then do
                writeIORef firstFail False
                throwIO (AcceptedFailure "fail once")
              else pure input
      outcomes <- retryBatch settings (map action [0, 1, 2])
      readIORef countRef `shouldReturn` 4
      outcomes `shouldSatisfy` \case
        [Right zero, Right one, Right two] ->
          zero == 0 && one == 1 && two == 2
        _ -> False

-- | A retryable failure, the @ValueError@ of @test_retrying@.
newtype AcceptedFailure = AcceptedFailure Text
  deriving stock (Eq, Show)

instance Exception AcceptedFailure

-- | A failure the retry refuses, the @RuntimeError@ of @test_retrying@.
newtype RefusedFailure = RefusedFailure Text
  deriving stock (Eq, Show)

instance Exception RefusedFailure

-- | Whether a failure is the accepted one.
acceptsAcceptedFailure :: SomeException -> Bool
acceptsAcceptedFailure failure =
  isJust (fromException failure :: Maybe AcceptedFailure)

-- | A run manager with the given tags and no other value.
sampleRun :: RunManager
sampleRun =
  RunManager
    { runManagerId = RunId "00000000-0000-0000-0000-000000000007"
    , runManagerParentId = Nothing
    , runManagerHandlers = []
    , runManagerInheritableHandlers = []
    , runManagerTags = []
    , runManagerInheritableTags = []
    , runManagerMetadata = Map.empty
    , runManagerInheritableMetadata = Map.empty
    , runManagerLog = \_ -> pure ()
    }
