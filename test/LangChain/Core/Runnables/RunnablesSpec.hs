-- | Tests for the runnable graph engine: invoking a 'Runnable' with one value,
-- filling in the defaults of an absent configuration, and the propagation of a
-- runnable's error.
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module LangChain.Core.Runnables.RunnablesSpec (spec) where

import Control.Exception (try)
import Data.Aeson (Value (..))
import LangChain.Core.Runnables.Config (Error (Error))
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList, streamNext)
import LangChain.Core.Runnables.Node (runnableCall)
import LangChain.Core.Runnables.Types
  ( RunnableConfig
  , batch
  , batchResults
  , BatchMode (RaiseOnError, ReturnErrors)
  , BatchResult (BatchOk, BatchFailed)
  , callbacks
  , concurrencyLimit
  , configsForBatch
  , defaultBatch
  , defaultRunnableConfig
  , ensureConfig
  , fromFunction
  , invoke
  , metadata
  , recursionLimit
  , Runnable (Runnable)
  , runnableStream
  , runnableTransform
  , runId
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

-- | A runnable that always raises the same error.
--
-- GHC infers the runnable's type from the argument kinds and the lambda body, so no
-- explicit signature is needed: the step's body 'Left (Error "boom")' fixes the
-- result kind to the inputs used elsewhere.
erroringRunnable :: Runnable i o c
erroringRunnable = Runnable (Nothing :: Maybe (RunnableConfig c)) (\_input _config -> Left (Error "boom"))

-- | A value runnable that always raises the same error, so a call through
-- 'runnableCall' returns the error of a step that returns a 'Value'.
valueErroringRunnable :: ValueRunnable
valueErroringRunnable = Runnable (Nothing :: Maybe (RunnableConfig ())) (\_input _config -> Left (Error "boom"))

-- | Read every item of a stream, in order.
readAll :: Stream a -> IO [a]
readAll stream = do
  item <- streamNext stream
  case item of
    Nothing -> pure []
    Just x -> do
      rest <- readAll stream
      pure (x : rest)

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
  describe "batching" $ do
    it "keeps the order of the batch" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchOk 3, BatchOk 4]
    it "runs each input with the configuration of its position" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- defaultBatch r (configsForBatch cfg ([1, 2, 3] :: [Int])) [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchOk 3, BatchOk 4]
    it "runs at most the concurrency limit at once over ten inputs" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig { concurrencyLimit = Just 3 } :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1 .. 10]
      results `shouldBe` map BatchOk [2 .. 11]
    it "returns a failing element in place and keeps running the others" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchFailed (Error "boom"), BatchOk 4]
    it "returns the outputs of a batch in order" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- batch r cfg [1, 2, 3]
      outcome `shouldBe` Right [2, 3, 4]
    it "returns the first error of a batch" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- batch r cfg [1, 2, 3]
      outcome `shouldBe` Left (Error "boom")
    it "rethrows the first failure in raise-on-error mode" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- try (batchResults r cfg RaiseOnError [1, 2, 3] :: IO [BatchResult Int])
      outcome `shouldBe` Left (Error "boom")
    it "copies one configuration per element and applies its run id only to the first" $ do
      let cfg = defaultRunnableConfig { runId = Just "r1" } :: RunnableConfig ()
      configsForBatch cfg ([1, 2, 3] :: [Int]) `shouldBe` [cfg, cfg { runId = Nothing }, cfg { runId = Nothing }]
    it "returns an empty list for an empty batch" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors []
      results `shouldBe` []
  describe "streaming" $ do
    it "streams the single invoke result 2 and ends" $ do
      let r = fromFunction valueRunnableWith :: ValueRunnable
      stream <- runnableStream r defaultRunnableConfig (String "1")
      chunks <- readAll stream
      chunks `shouldBe` [String "2"]
  describe "transforming" $ do
    it "transforms the identity lambda over the chunks a and b into ab" $ do
      let r = fromFunction id :: ValueRunnable
      stream <- streamOfList ([String "a", String "b"] :: [Value])
      transformed <- runnableTransform r defaultRunnableConfig stream
      chunks <- readAll transformed
      chunks `shouldBe` [String "ab"]
    it "keeps the last chunk when the next chunk is not addable" $ do
      let r = fromFunction id :: ValueRunnable
      stream <- streamOfList ([String "a", Number 5] :: [Value])
      transformed <- runnableTransform r defaultRunnableConfig stream
      chunks <- readAll transformed
      chunks `shouldBe` [Number 5]
