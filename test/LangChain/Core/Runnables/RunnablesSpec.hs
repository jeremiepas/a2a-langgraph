-- | Tests for the runnable graph engine: invoking a 'Runnable' with one value,
-- filling in the defaults of an absent configuration, and the propagation of a
-- runnable's error.
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module LangChain.Core.Runnables.RunnablesSpec (spec) where

import Data.Aeson (Value (String))
import LangChain.Core.Runnables.Node (runnableCall)
import LangChain.Core.Runnables.Types
  ( RunnableConfig
  , callbacks
  , concurrencyLimit
  , defaultRunnableConfig
  , Error (Error)
  , ensureConfig
  , fromFunction
  , invoke
  , metadata
  , recursionLimit
  , Runnable (Runnable)
  , tags
  , ValueRunnable
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A value runnable that maps the input "1" to the output "2".
valueRunnableWith :: Value -> Value
valueRunnableWith (String "1") = String "2"
valueRunnableWith other = other

-- | A concrete configuration pinned to the unit callback type, so the polymorphic
-- callback type variable is resolved and the configuration comparisons are unambiguous.
testConfig :: RunnableConfig ()
testConfig = defaultRunnableConfig

-- | A value runnable that always raises the same error.
--
-- GHC infers the runnable's type from the argument kinds and the lambda body, so no
-- explicit signature is needed: the step's body 'Left (Error "boom")' fixes the
-- result kind to '()', matching the "1".."2" values used elsewhere.
erroringRunnable :: Runnable i o
erroringRunnable = Runnable (Nothing :: Maybe (forall c. RunnableConfig c)) (\_input _config -> Left (Error "boom"))

-- | A value runnable that always raises the same error, so a call through
-- 'runnableCall' returns the error of a step that returns a 'Value'.
valueErroringRunnable :: ValueRunnable
valueErroringRunnable = Runnable (Nothing :: Maybe (forall c. RunnableConfig c)) (\_input _config -> Left (Error "boom"))

spec :: Spec
spec = describe "the runnable graph engine" $ do
  describe "invoke" $ do
    it "invokes a value runnable built from a function" $
      invoke (fromFunction valueRunnableWith :: ValueRunnable) defaultRunnableConfig (String "1") `shouldBe` Right (String "2")
    it "returns the error a runnable raises unchanged" $
      (invoke erroringRunnable defaultRunnableConfig (String "1") :: Either Error Value) `shouldBe` Left (Error "boom")
  describe "runnableCall" $ do
    it "round-trips a value through a runnable with a configuration" $
      runnableCall (fromFunction valueRunnableWith :: ValueRunnable) (String "1") defaultRunnableConfig `shouldBe` Right (String "2")
    it "returns the error a runnable raises unchanged" $
      runnableCall valueErroringRunnable (String "1") defaultRunnableConfig `shouldBe` Left (Error "boom")
  describe "the configuration of an absent configuration" $ do
    it "fills in the defaults of an absent configuration" $
      (ensureConfig Nothing :: RunnableConfig ()) `shouldBe` testConfig
    it "uses the default recursion limit" $
      recursionLimit testConfig `shouldBe` 25
    it "carries no tags" $
      tags testConfig `shouldBe` []
    it "carries no metadata" $
      metadata testConfig `shouldBe` []
    it "carries no callbacks" $
      callbacks testConfig `shouldBe` []
    it "has no concurrency limit" $
      concurrencyLimit testConfig `shouldBe` Nothing
