-- | Tests for the callbacks of a call: the chain run every combinator opens,
-- the child configuration of nested calls and the tags of the children, the
-- run identifier of a configuration, and the handlers a call reports to.
module LangChain.Core.Runnables.CallbacksSpec (spec) where

import Control.Exception (throwIO, try)
import Data.Aeson (object, (.=))
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import LangChain.Core.Callbacks.Base (RunId (..))
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import LangChain.Core.Tracers.Base (tracerHandler)
import LangChain.Core.Tracers.RunCollector (collectedRuns, newRunCollector, runCollectorTracer)
import LangChain.Core.Tracers.Schemas (Run (..))
import Test.Hspec hiding (parallel)

-- | Add one to an integer value.
addOne :: ValueRunnable
addOne = intLambda "add_one" (+ 1)

-- | Multiply an integer value by two.
timesTwo :: ValueRunnable
timesTwo = intLambda "times_two" (* 2)

-- | The starts of the given name.
named :: Text -> [ChainStart] -> [ChainStart]
named name = filter ((== Just name) . startName)

-- | The one start of the given name.
theStart :: Text -> [ChainStart] -> IO ChainStart
theStart name starts = case named name starts of
  [start] -> pure start
  other -> fail ("expected one start named " <> show name <> ", found " <> show (length other))

spec :: Spec
spec = describe "the callbacks of a call" $ do
  it "records one chain start and one chain end for one invocation" $ do
    (handler, events) <- recorder "one-run"
    _ <- invoke addOne (number 1) (Just (handlersConfig [handler]))
    recorded <- events
    map startName (chainStarts recorded) `shouldBe` [Just "add_one"]
    map snd (chainEnds recorded) `shouldBe` [number 2]
    chainErrors recorded `shouldBe` []
  it "reports the failure of a call as a chain error and raises it" $ do
    (handler, events) <- recorder "failing-run"
    let failing = intLambdaIO "failing" (\_ -> throwIO (ValueError "boom"))
    outcome <- try (invoke failing (number 1) (Just (handlersConfig [handler])))
    outcome `shouldBe` Left (ValueError "boom")
    recorded <- events
    length (chainStarts recorded) `shouldBe` 1
    length (chainErrors recorded) `shouldBe` 1
    chainEnds recorded `shouldBe` []
  it "uses the run identifier of the configuration as the run's own identifier" $ do
    (handler, events) <- recorder "run-id"
    let config = (handlersConfig [handler]) {rcRunId = Just (RunId "my-run")}
    _ <- invoke (sequenceToValue (runnableSequence (addOne :| [timesTwo]))) (number 1) (Just config)
    starts <- chainStarts <$> events
    length starts `shouldBe` 3
    root <- theStart "RunnableSequence" starts
    startRunId root `shouldBe` RunId "my-run"
    startParent root `shouldBe` Nothing
    map startParent (named "add_one" starts <> named "times_two" starts)
      `shouldBe` [Just (RunId "my-run"), Just (RunId "my-run")]
  it "fails every run of a sequence batch that a failed step ends" $ do
    (handler, events) <- recorder "sequence-batch"
    let failOnTwo = intLambdaIO "fail_on_two" (\x -> if x == 2 then throwIO (ValueError "two") else pure x)
        chain = sequenceToValue (runnableSequence (failOnTwo :| [timesTwo]))
    outcome <- try (batch chain (map number [1, 2, 3]) (Just (handlersConfig [handler])))
    outcome `shouldBe` Left (ValueError "two")
    recorded <- events
    let roots = named "RunnableSequence" (chainStarts recorded)
    length roots `shouldBe` 3
    filter (`elem` map startRunId roots) (chainErrors recorded) `shouldMatchList` map startRunId roots
    named "times_two" (chainStarts recorded) `shouldBe` []
  it "names a run after the run name of the configuration" $ do
    (handler, events) <- recorder "run-name"
    _ <- invoke addOne (number 1) (Just (handlersConfig [handler]) {rcRunName = Just "renamed"})
    map startName . chainStarts <$> events `shouldReturn` [Just "renamed"]
  it "gives a two-step chain one root run with two child runs" $ do
    collector <- newRunCollector Nothing
    let config = handlersConfig [tracerHandler (runCollectorTracer collector)]
    _ <- invoke (sequenceToValue (runnableSequence (addOne :| [timesTwo]))) (number 1) (Just config)
    runs <- collectedRuns collector
    length runs `shouldBe` 1
    case runs of
      [root] -> do
        runName root `shouldBe` "RunnableSequence"
        map runName (runChildRuns root) `shouldBe` ["add_one", "times_two"]
        map runParentId (runChildRuns root) `shouldBe` [Just (runId root), Just (runId root)]
      _ -> pure ()
  it "tags sequence steps seq:step:1, seq:step:2, parallel entries map:key:<key>, conditions condition:<n>, bodies branch:<n> and the default branch:default" $ do
    (handler, events) <- recorder "tag-table"
    let isBig = withName "is_big" (coerceToRunnable ((> 10) :: Int -> Bool))
        branch = runnableBranch ((isBig, withName "big" addOne) :| []) (withName "small" timesTwo)
        parallel = runnableParallel [("left", withName "left_entry" addOne), ("right", withName "right_entry" timesTwo)]
        chain = sequenceToValue (runnableSequence (branch :| [parallel]))
        config = (handlersConfig [handler]) {rcTags = ["user"]}
    output <- invoke chain (number 1) (Just config)
    output `shouldBe` object ["left" .= (3 :: Int), "right" .= (4 :: Int)]
    starts <- chainStarts <$> events
    let tagsOf name = startTags <$> theStart name starts
    tagsOf "RunnableSequence" `shouldReturn` ["user"]
    tagsOf "RunnableBranch" `shouldReturn` ["seq:step:1", "user"]
    tagsOf "is_big" `shouldReturn` ["condition:1", "user"]
    tagsOf "small" `shouldReturn` ["branch:default", "user"]
    tagsOf "RunnableParallel<left,right>" `shouldReturn` ["seq:step:2", "user"]
    tagsOf "left_entry" `shouldReturn` ["map:key:left", "user"]
    tagsOf "right_entry" `shouldReturn` ["map:key:right", "user"]
    _ <- invoke branch (number 20) (Just (handlersConfig [handler]))
    bigStarts <- named "big" . chainStarts <$> events
    map startTags bigStarts `shouldBe` [["branch:1"]]
  it "tags a retry attempt after the first retry:attempt:<n>" $ do
    (handler, events) <- recorder "retry-tags"
    attempts <- newIORef (0 :: Int)
    let flaky =
          intLambdaIO "flaky" $ \x -> do
            n <- atomicModifyIORef' attempts (\k -> (k + 1, k + 1))
            if n < 3 then throwIO (ValueError "again") else pure x
        settings = defaultRetrySettings {retryWaitExponential = False}
    _ <- invoke (withRetry settings flaky) (number 1) (Just (handlersConfig [handler]))
    starts <- chainStarts <$> events
    map startTags (named "flaky" starts) `shouldBe` [[], ["retry:attempt:2"], ["retry:attempt:3"]]
    root <- theStart "RunnableRetry" starts
    map startParent (named "flaky" starts) `shouldBe` replicate 3 (Just (startRunId root))
  it "reports no event to a handler the configuration does not carry" $ do
    (outer, outerEvents) <- recorder "outer"
    (inner, innerEvents) <- recorder "inner"
    let boundStep = bindingRunnable (withConfig (handlersConfig [inner]) (bound addOne))
        chain = sequenceToValue (runnableSequence (boundStep :| [timesTwo]))
    _ <- invoke chain (number 1) (Just (handlersConfig [outer]))
    _ <- invoke timesTwo (number 1) Nothing
    map startName . chainStarts <$> innerEvents `shouldReturn` [Just "add_one"]
    map startName . chainStarts <$> outerEvents
      `shouldReturn` [Just "RunnableSequence", Just "add_one", Just "times_two"]
