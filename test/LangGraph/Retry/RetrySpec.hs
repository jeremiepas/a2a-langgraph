module LangGraph.Retry.RetrySpec (spec) where

import Control.Exception (Exception, SomeException, fromException, toException)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Retry
  ( FailureClass (..)
  , NodeFailure (..)
  , NodeConnectionError (..)
  , NodeHttpError (..)
  , NodeProgrammingError (..)
  , ProgrammingErrorKind (InvalidArgument, Type)
  , classifyFailure
  , defaultRetryOn
  )
import LangGraph.Types
  ( GraphError (NodeTimeoutError)
  , RetryPolicy (..)
  , TimeoutKind (TimeoutRun)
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
