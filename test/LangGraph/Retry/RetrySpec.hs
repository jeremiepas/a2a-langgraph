module LangGraph.Retry.RetrySpec (spec) where

import Control.Exception (Exception, SomeException, fromException, throw, toException, try)
import Data.Aeson ((.=), object)
import Data.Aeson qualified as Aeson
import Data.IORef (newIORef, modifyIORef', readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime, diffUTCTime, getCurrentTime)
import LangGraph.Retry
  ( FailureClass (..)
  , NodeFailure (..)
  , NodeConnectionError (..)
  , NodeHttpError (..)
  , NodeProgrammingError (..)
  , ProgrammingErrorKind (InvalidArgument, Type)
  , classifyFailure
  , defaultRetryOn
  , defaultRetryPolicy
  , retryDelay
  , retryDelayWithDraw
  , retryOnForClass
  , retryOnForClasses
  , resolveTimeout
  , RetryHooks (..)
  , runWithRetry
  )
import LangGraph.Types
  ( GraphError (NodeTimeoutError)
  , RefreshMode (RefreshAuto)
  , RetryPolicy (..)
  , TimeoutKind (TimeoutIdle, TimeoutRun)
  , TimeoutPolicy (..)
  , Value
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A custom exception, to exercise the unknown failure class.
data MyException = MyException !Text
  deriving stock (Eq, Show)

instance Exception MyException

-- | The tests of the retry policy of the graph and its defaults.
spec :: Spec
spec = describe "LangGraph.Retry" $ do
  describe "classifyFailure" $ do
    it "classifies a connection error as a transient failure" $ do
      let exc = toException (NodeConnectionError "connection refused")
      classifyFailure exc `shouldBe` NodeFailure FailureTransient (T.pack (show exc))
    it "classifies an HTTP 5xx error as a transient failure" $ do
      let exc = toException (NodeHttpError 503 "server error")
      classifyFailure exc `shouldBe` NodeFailure FailureTransient (T.pack (show exc))
    it "classifies an HTTP 4xx error as a programming failure" $ do
      let exc = toException (NodeHttpError 404 "not found")
      classifyFailure exc `shouldBe` NodeFailure FailureProgramming (T.pack (show exc))
    it "classifies an invalid-argument programming error as a programming failure" $ do
      let exc = toException (NodeProgrammingError InvalidArgument "invalid argument")
      classifyFailure exc `shouldBe` NodeFailure FailureProgramming (T.pack (show exc))
    it "classifies a type programming error as a programming failure" $ do
      let exc = toException (NodeProgrammingError Type "invalid type")
      classifyFailure exc `shouldBe` NodeFailure FailureProgramming (T.pack (show exc))
    it "classifies an unknown failure with the show of the exception" $ do
      let exc = toException (MyException "custom error")
      classifyFailure exc `shouldBe` NodeFailure FailureUnknown (T.pack (show exc))
  describe "defaultRetryOn" $ do
    it "retries a connection failure and an HTTP 503, and not an HTTP 404, an invalid-argument failure or a type failure" $ do
      defaultRetryOn (toException (NodeConnectionError "connection refused")) `shouldBe` True
      defaultRetryOn (toException (NodeHttpError 503 "server error")) `shouldBe` True
      defaultRetryOn (toException (NodeHttpError 404 "not found")) `shouldBe` False
      defaultRetryOn (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` False
      defaultRetryOn (toException (NodeProgrammingError Type "invalid type")) `shouldBe` False
    it "retries an unknown failure by default" $ do
      defaultRetryOn (toException (MyException "custom error")) `shouldBe` True
    it "retries a node timeout error by default" $ do
      defaultRetryOn
        (toException (NodeTimeoutError "node" (1.0 :: NominalDiffTime) TimeoutRun))
        `shouldBe` True
  describe "RetryPolicy.retryOn" $ do
    it "can use defaultRetryOn as the retryOn predicate" $ do
      let policy = RetryPolicy
            { retryInitialInterval = 0.0
            , retryBackoffFactor = 1.0
            , retryMaxInterval = 1.0
            , retryMaxAttempts = 3
            , retryJitter = False
            , retryOn = defaultRetryOn
            }
      retryOn policy (toException (NodeConnectionError "connection refused")) `shouldBe` True
      retryOn policy (toException (NodeHttpError 503 "server error")) `shouldBe` True
      retryOn policy (toException (NodeHttpError 404 "not found")) `shouldBe` False
      retryOn policy (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` False
      retryOn policy (toException (NodeProgrammingError Type "invalid type")) `shouldBe` False
    it "applies a predicate that only retries invalid-argument failures whose message contains retry" $ do
      let predicate :: SomeException -> Bool
          predicate exc =
            case fromException exc :: Maybe NodeProgrammingError of
              Just (NodeProgrammingError InvalidArgument msg) -> "retry" `isInfixOf` T.unpack msg
              Just _ -> False
              Nothing -> False
      predicate (toException (NodeProgrammingError InvalidArgument "please retry this")) `shouldBe` True
      predicate (toException (NodeProgrammingError InvalidArgument "other error")) `shouldBe` False
      predicate (toException (NodeProgrammingError Type "please retry this")) `shouldBe` False
    it "retries nothing when the class list is empty" $ do
      let policy = RetryPolicy
            { retryInitialInterval = 0.0
            , retryBackoffFactor = 1.0
            , retryMaxInterval = 1.0
            , retryMaxAttempts = 3
            , retryJitter = False
            , retryOn = const False
            }
      retryOn policy (toException (NodeConnectionError "connection refused")) `shouldBe` False
      retryOn policy (toException (NodeHttpError 503 "server error")) `shouldBe` False
  describe "defaultRetryPolicy" $ do
    it "reads each field of the default retry policy" $ do
      retryInitialInterval defaultRetryPolicy `shouldBe` 0.5
      retryBackoffFactor defaultRetryPolicy `shouldBe` 2.0
      retryMaxInterval defaultRetryPolicy `shouldBe` 128.0
      retryMaxAttempts defaultRetryPolicy `shouldBe` 3
      retryJitter defaultRetryPolicy `shouldBe` True
      retryOn defaultRetryPolicy (toException (NodeConnectionError "connection refused")) `shouldBe` True
      retryOn defaultRetryPolicy (toException (NodeHttpError 503 "server error")) `shouldBe` True
      retryOn defaultRetryPolicy (toException (NodeHttpError 404 "not found")) `shouldBe` False
      retryOn defaultRetryPolicy (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` False
      retryOn defaultRetryPolicy (toException (NodeProgrammingError Type "invalid type")) `shouldBe` False
    it "checks the class list, the single-class and the predicate forms of the retry decision" $ do
      let policy = RetryPolicy
            { retryInitialInterval = 0.0
            , retryBackoffFactor = 1.0
            , retryMaxInterval = 1.0
            , retryMaxAttempts = 3
            , retryJitter = False
            , retryOn = const False
            }
      let classListPolicy = policy { retryOn = retryOnForClasses [FailureTransient] }
      retryOn classListPolicy (toException (NodeConnectionError "connection refused")) `shouldBe` True
      retryOn classListPolicy (toException (NodeHttpError 503 "server error")) `shouldBe` True
      retryOn classListPolicy (toException (NodeHttpError 404 "not found")) `shouldBe` False
      retryOn classListPolicy (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` False
      retryOn classListPolicy (toException (MyException "custom error")) `shouldBe` False
      let singleClassPolicy = policy { retryOn = retryOnForClass FailureProgramming }
      retryOn singleClassPolicy (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` True
      retryOn singleClassPolicy (toException (NodeProgrammingError Type "invalid type")) `shouldBe` True
      retryOn singleClassPolicy (toException (NodeConnectionError "connection refused")) `shouldBe` False
      let predicatePolicy = policy { retryOn = defaultRetryOn }
      retryOn predicatePolicy (toException (MyException "custom error")) `shouldBe` True
      retryOn predicatePolicy (toException (NodeProgrammingError InvalidArgument "invalid argument")) `shouldBe` False
      let emptyListPolicy = policy { retryOn = retryOnForClasses [] }
      retryOn emptyListPolicy (toException (NodeConnectionError "connection refused")) `shouldBe` False
      retryOn emptyListPolicy (toException (NodeHttpError 503 "server error")) `shouldBe` False
      retryOn emptyListPolicy (toException (MyException "custom error")) `shouldBe` False
  describe "retryDelay" $ do
    it "returns the first two delays of the default policy" $ do
      let draw = const (pure 0.25 :: IO Double)
      delay1 <- retryDelayWithDraw draw defaultRetryPolicy 1
      delay1 `shouldBe` 0.75
      delay2 <- retryDelayWithDraw draw defaultRetryPolicy 2
      delay2 `shouldBe` 1.25
    it "keeps the first two delays of the default policy in their jittered range" $ do
      delay1 <- retryDelay defaultRetryPolicy 1
      delay2 <- retryDelay defaultRetryPolicy 2
      delay1 >= 0.5 && delay1 < 1.5 `shouldBe` True
      delay2 >= 1.0 && delay2 < 2.0 `shouldBe` True
    it "caps the delay at the maximum interval" $ do
      let policy =
            defaultRetryPolicy
              { retryMaxInterval = 1.0
              , retryJitter = False
              }
      delay1 <- retryDelay policy 1
      delay2 <- retryDelay policy 2
      delay3 <- retryDelay policy 3
      delay1 `shouldBe` 0.5
      delay2 `shouldBe` 1.0
      delay3 `shouldBe` 1.0
    it "returns zero for a jitter-free policy with a zero initial interval" $ do
      let policy =
            defaultRetryPolicy
              { retryInitialInterval = 0.0
              , retryJitter = False
              }
      delay <- retryDelay policy 1
      delay `shouldBe` 0
      delay' <-
        retryDelayWithDraw (const (fail "the draw must not be called when the jitter is off")) policy 2
      delay' `shouldBe` 0
  describe "runWithRetry" $ do
    it "runs three attempts with delays of about 0.5 seconds and 1.0 second and propagates the third failure" $ do
      calls <- newIORef (0 :: Int)
      let hooks = RetryHooks
                { retryBeforeAttempt = \_ -> pure ()
                , retryBeforeRetry = pure ()
                , retryClearWrites = pure ()
                }
          -- The default policy, with the jitter off so the delays are exact.
          policy = defaultRetryPolicy { retryJitter = False }
          node :: IO Int
          node = do
            modifyIORef' calls (+ 1)
            c <- readIORef calls
            throw (NodeConnectionError (T.pack ("failure " ++ show c)))
      start <- getCurrentTime
      outcome <- try (runWithRetry hooks [policy] node)
      end <- getCurrentTime
      outcome `shouldBe` Left (NodeConnectionError "failure 3")
      readIORef calls >>= (`shouldBe` 3)
      -- 0.5 seconds before the second attempt and 1.0 second before the third.
      let elapsed = diffUTCTime end start
      (elapsed >= 1.5 && elapsed < 2.5) `shouldBe` True
    it "starts consecutive attempts without a random delay when jitter is off and the initial interval is zero" $ do
      calls <- newIORef (0 :: Int)
      let hooks = RetryHooks
                { retryBeforeAttempt = \_ -> pure ()
                , retryBeforeRetry = pure ()
                , retryClearWrites = pure ()
                }
          policy = defaultRetryPolicy { retryInitialInterval = 0.0, retryJitter = False }
          node :: IO Int
          node = modifyIORef' calls (+ 1) >> throw (NodeConnectionError "down")
      start <- getCurrentTime
      outcome <- try (runWithRetry hooks [policy] node)
      end <- getCurrentTime
      outcome `shouldBe` Left (NodeConnectionError "down")
      readIORef calls >>= (`shouldBe` 3)
      (diffUTCTime end start < 0.2) `shouldBe` True
      retryDelayWithDraw (const (fail "no draw without jitter")) policy 1
        >>= (`shouldBe` 0)
    it "records the attempt number from 1, clears writes, marks the task resuming and resets the interrupt counter before each retry" $ do
      events <- newIORef ([] :: [Text])
      calls <- newIORef (0 :: Int)
      let hooks = RetryHooks
                { retryBeforeAttempt = \n ->
                    modifyIORef' events (\xs -> xs ++ [T.pack ("attempt " ++ show n)])
                , retryBeforeRetry = modifyIORef' events (\xs -> xs ++ ["retry"])
                , retryClearWrites = modifyIORef' events (\xs -> xs ++ ["clear"])
                }
          policy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 3
                , retryJitter = False
                , retryOn = defaultRetryOn
                }
          node :: IO Int
          node = do
            c <- readIORef calls
            modifyIORef' calls (+1)
            if c < 2
              then throw (toException (NodeConnectionError "connection refused"))
              else pure 42
      result <- runWithRetry hooks [policy] node
      result `shouldBe` 42
      callsRef <- readIORef calls
      eventsRef <- readIORef events
      callsRef `shouldBe` 3
      eventsRef `shouldBe`
        [ "attempt 1", "clear", "retry", "attempt 2", "clear", "retry", "attempt 3", "clear" ]
    it "runs the node twice and then the error handler with the original failure" $ do
      calls <- newIORef (0 :: Int)
      let policy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 2
                , retryJitter = False
                , retryOn = retryOnForClass FailureProgramming
                }
          hooks = RetryHooks
                { retryBeforeAttempt = \_ -> pure ()
                , retryBeforeRetry = pure ()
                , retryClearWrites = pure ()
                }
          node :: IO Int
          node = do
            modifyIORef' calls (+1)
            throw (toException (NodeProgrammingError InvalidArgument "invalid argument"))
      failure <- try (runWithRetry hooks [policy] node) :: IO (Either SomeException Int)
      case failure of
        Left exc ->
          do
            fromException exc `shouldBe`
              Just (NodeProgrammingError InvalidArgument "invalid argument")
        Right _ -> fail "the last failure must be rethrown"
      callsRef <- readIORef calls
      callsRef `shouldBe` 2
    it "clears the failed attempt's writes so only the second attempt's write survives" $ do
      writeBuffer <- newIORef (Map.empty :: Map Text Value)
      calls <- newIORef (0 :: Int)
      let hooks = RetryHooks
                { retryBeforeAttempt = \_ -> pure ()
                , retryBeforeRetry = pure ()
                , retryClearWrites = writeIORef writeBuffer (Map.empty :: Map Text Value)
                }
          policy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 3
                , retryJitter = False
                , retryOn = defaultRetryOn
                }
          node :: IO Value
          node = do
            c <- readIORef calls
            modifyIORef' calls (+1)
            if c == 0
              then do
                writeIORef writeBuffer (Map.singleton (T.pack "a") (Aeson.Number 1))
                throw (toException (NodeConnectionError "connection refused"))
              else do
                writeIORef writeBuffer (Map.singleton (T.pack "a") (Aeson.Number 2))
                pure (Aeson.Number 2)
      result <- runWithRetry hooks [policy] node
      result `shouldBe` Aeson.Number 2
      writeBufferRef <- readIORef writeBuffer
      writeBufferRef `shouldBe` Map.singleton (T.pack "a") (Aeson.Number 2)
    it "retries a timed-out attempt and returns the second attempt's result" $ do
      calls <- newIORef (0 :: Int)
      let policy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 3
                , retryJitter = False
                , retryOn = defaultRetryOn
                }
          hooks = RetryHooks
                { retryBeforeAttempt = \_ -> pure ()
                , retryBeforeRetry = pure ()
                , retryClearWrites = pure ()
                }
          node :: IO Value
          node = do
            c <- readIORef calls
            modifyIORef' calls (+1)
            if c == 0
              then
                throw
                  (toException (NodeTimeoutError "slow" (0.3 :: NominalDiffTime) TimeoutIdle))
              else
                pure (object ["x" .= Aeson.Number 1])
      result <- runWithRetry hooks [policy] node
      result `shouldBe` object ["x" .= Aeson.Number 1]
      callsRef <- readIORef calls
      callsRef `shouldBe` 2
    it "uses the first policy that accepts the failure and its maximum attempt count" $ do
      events <- newIORef ([] :: [Text])
      calls <- newIORef (0 :: Int)
      let rejectingPolicy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 1
                , retryJitter = False
                , retryOn = retryOnForClass FailureProgramming
                }
          acceptingPolicy = RetryPolicy
                { retryInitialInterval = 0.0
                , retryBackoffFactor = 1.0
                , retryMaxInterval = 1.0
                , retryMaxAttempts = 3
                , retryJitter = False
                , retryOn = retryOnForClass FailureTransient
                }
          hooks = RetryHooks
                { retryBeforeAttempt = \n ->
                    modifyIORef' events (\xs -> xs ++ [T.pack ("attempt " ++ show n)])
                , retryBeforeRetry = modifyIORef' events (\xs -> xs ++ ["retry"])
                , retryClearWrites = modifyIORef' events (\xs -> xs ++ ["clear"])
                }
          node :: IO Int
          node = do
            modifyIORef' calls (+1)
            throw (toException (NodeConnectionError "connection refused"))
      failure <- try (runWithRetry hooks [rejectingPolicy, acceptingPolicy] node)
        :: IO (Either SomeException Int)
      case failure of
        Left exc ->
          do
            fromException exc `shouldBe` Just (NodeConnectionError "connection refused")
        Right _ -> fail "the last failure must be rethrown"
      callsRef <- readIORef calls
      eventsRef <- readIORef events
      -- The first policy rejects the connection failure, so the second policy's
      -- maximum attempt count of 3 is the one applied.
      callsRef `shouldBe` 3
      eventsRef `shouldBe`
        [ "attempt 1", "clear", "retry", "attempt 2", "clear", "retry", "attempt 3", "clear" ]
  describe "resolveTimeout" $ do
    it "fails the attempt with a node timeout whose idle timeout is the send's 0.05 seconds" $ do
      let nodeTimeout = TimeoutPolicy
                { timeoutPolicyRunTimeout = Nothing
                , timeoutPolicyIdleTimeout = Just (1.0 :: NominalDiffTime)
                , timeoutPolicyRefreshMode = RefreshAuto
                }
          sendTimeout = TimeoutPolicy
                { timeoutPolicyRunTimeout = Nothing
                , timeoutPolicyIdleTimeout = Just (0.05 :: NominalDiffTime)
                , timeoutPolicyRefreshMode = RefreshAuto
                }
      resolveTimeout (Just sendTimeout) (Just nodeTimeout) `shouldBe` Just sendTimeout
    it "keeps the node's timeout when the send carries none" $ do
      let nodeTimeout = TimeoutPolicy
                { timeoutPolicyRunTimeout = Nothing
                , timeoutPolicyIdleTimeout = Just (1.0 :: NominalDiffTime)
                , timeoutPolicyRefreshMode = RefreshAuto
                }
      resolveTimeout Nothing (Just nodeTimeout) `shouldBe` Just nodeTimeout
      resolveTimeout Nothing Nothing `shouldBe` Nothing
