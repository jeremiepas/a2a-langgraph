module LangChain.Core.Callbacks.BaseSpec (spec) where

import Control.Exception (SomeException, toException)
import LangChain.Core.Callbacks.Base
  ( HandlerIgnore (..)
  , RetryState (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldNotBe
  , shouldSatisfy
  )

-- | The tests of the callback vocabulary: the run identifier, the ignore flags and the retry state.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Base" $ do
  describe "RunId" $ do
    it "compares two identifiers of equal text as equal" $ do
      RunId "00000000-0000-0000-0000-000000000007"
        `shouldBe` RunId "00000000-0000-0000-0000-000000000007"

    it "compares two identifiers of different text as different" $ do
      RunId "00000000-0000-0000-0000-000000000007"
        `shouldNotBe` RunId "00000000-0000-0000-0000-000000000008"

  describe "HandlerIgnore" $ do
    it "ignores nothing by default" $ do
      defaultHandlerIgnore `shouldSatisfy` ignoresNothing

  describe "RetryState" $ do
    it "carries its attempt number, last failure and delay" $ do
      let failure = toException (userError "boom") :: SomeException
          state =
            RetryState
              { retryAttempt = 2
              , retryLastFailure = Just failure
              , retryDelaySeconds = 1.5
              }
      retryAttempt state `shouldBe` 2
      maybe False (const True) (retryLastFailure state) `shouldBe` True
      retryDelaySeconds state `shouldBe` 1.5

-- | Whether a default ignore record opts out of no event category.
ignoresNothing :: HandlerIgnore -> Bool
ignoresNothing ignore =
  not (ignoreLlm ignore)
    && not (ignoreChatModel ignore)
    && not (ignoreChain ignore)
    && not (ignoreAgent ignore)
    && not (ignoreRetriever ignore)
    && not (ignoreRetry ignore)
    && not (ignoreCustomEvent ignore)
