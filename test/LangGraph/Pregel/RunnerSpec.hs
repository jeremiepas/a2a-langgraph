{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Pregel.RunnerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar)
import Control.Exception (IOException, onException, throwIO, toException, try)
import Data.List (isInfixOf)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import LangGraph.Concurrency (WaitOutcome (..), waitAsync)
import LangGraph.Pregel.Executor (SubmitFlags (..), withBackgroundExecutor)
import LangGraph.Pregel.Node (NodeResult (..))
import LangGraph.Pregel.Runner
  ( FailedTask (..)
  , PregelExecutableTask (..)
  , PregelRunner (..)
  , TaskGroup (..)
  , TickOptions (..)
  , awaitTaskGroup
  , commit
  , groupShouldStop
  , newTaskGroup
  , noWritesChannel
  , tick
  )
import LangGraph.Retry (NodeConnectionError (..), defaultRetryPolicy)
import LangGraph.Scratchpad (PregelScratchpad (..), newScratchpad, nextInterrupt)
import LangGraph.Types (CacheKey (..), GraphError (..), Interrupt (..), PathSegment (..), RetryPolicy (..), configTags)
import LangGraph.Types.Config (defaultRunConfig)
import GHC.IO.Exception (IOErrorType (TimeExpired))
import System.IO.Error (ioeGetErrorType)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

-- | A task with the given identifier and path, every other field set to a
-- distinct value.
mkTask :: Text -> [PathSegment] -> IO PregelExecutableTask
mkTask ident path = do
  writes <- newIORef [("chan", Aeson.toJSON (1 :: Int))]
  resuming <- newIORef False
  pure
    PregelExecutableTask
      { execTaskName = "node"
      , execTaskInput = Aeson.toJSON ("in" :: Text)
      , execTaskProc = \input _ -> pure (NodeUpdate input)
      , execTaskWrites = writes
      , execTaskConfig = defaultRunConfig {configTags = ["t"]}
      , execTaskTriggers = ["trig"]
      , execTaskRetryPolicies = [defaultRetryPolicy {retryMaxAttempts = 2}]
      , execTaskCacheKey = Just (CacheKey "key")
      , execTaskId = ident
      , execTaskPath = path
      , execTaskWriters = [\_ _ -> pure ()]
      , execTaskSubgraphs = ["sub"]
      , execTaskScratchpad = Nothing
      , execTaskResuming = resuming
      }

-- | Read every field of a task back and check it against the expected identifier and path.
checkTask :: Text -> [PathSegment] -> PregelExecutableTask -> IO ()
checkTask ident path t = do
  execTaskName t `shouldBe` "node"
  execTaskInput t `shouldBe` Aeson.toJSON ("in" :: Text)
  r <- execTaskProc t (execTaskInput t) (execTaskConfig t)
  r `shouldBe` NodeUpdate (Aeson.toJSON ("in" :: Text))
  readIORef (execTaskWrites t) `shouldReturn` [("chan", Aeson.toJSON (1 :: Int))]
  configTags (execTaskConfig t) `shouldBe` ["t"]
  execTaskTriggers t `shouldBe` ["trig"]
  map retryMaxAttempts (execTaskRetryPolicies t) `shouldBe` [2]
  execTaskCacheKey t `shouldBe` Just (CacheKey "key")
  execTaskId t `shouldBe` ident
  execTaskPath t `shouldBe` path
  length (execTaskWriters t) `shouldBe` 1
  execTaskSubgraphs t `shouldBe` ["sub"]

spec :: Spec
spec = describe "LangGraph.Pregel.Runner" $ do
  describe "PregelExecutableTask" $ do
    it "reads every field back from a pull task" $ do
      let path = [PathText "__pregel_pull", PathText "node"]
      t <- mkTask "pull-id" path
      checkTask "pull-id" path t
    it "reads every field back from a push task" $ do
      let path = [PathText "__pregel_push", PathInt 0]
      t <- mkTask "push-id" path
      checkTask "push-id" path t
  describe "TickOptions" $ do
    it "reads every field back" $ do
      let opts =
            TickOptions
              { tickTimeout = Just 1.5
              , tickRetryPolicies = [defaultRetryPolicy]
              , tickReraise = True
              , tickGetWaiter = Just (pure ())
              , tickScheduleTask = Nothing
              , tickIsHandled = \_ _ -> False
              }
      tickTimeout opts `shouldBe` Just 1.5
      length (tickRetryPolicies opts) `shouldBe` 1
      tickReraise opts `shouldBe` True
      isJust (tickGetWaiter opts) `shouldBe` True
      isNothing (tickScheduleTask opts) `shouldBe` True
  describe "PregelRunner" $ do
    it "reads every field back" $ do
      written <- newIORef []
      finished <- newIORef []
      withBackgroundExecutor
        ( \submit -> do
            let runner =
                  PregelRunner
                    { runnerSubmit = submit
                    , runnerPutWrites = \ident ws -> modifyIORef' written ((ident, ws) :)
                    , runnerNodeFinished = Just (\n -> modifyIORef' finished (n :))
                    }
            runnerPutWrites runner "id" [("c", Aeson.Null)]
            mapM_ ($ "node") (runnerNodeFinished runner)
            h <- runnerSubmit runner (SubmitFlags False False) (pure (7 :: Int))
            waitAsync h
        )
        `shouldReturn` 7
      readIORef written `shouldReturn` [("id", [("c", Aeson.Null)])]
      readIORef finished `shouldReturn` ["node"]
  describe "TaskGroup" $ do
    let fail1 = FailedTask "t" (toException (userError "bad")) False
        interrupt1 = FailedTask "t" (toException (GraphInterrupt [])) False
        handled1 = FailedTask "t" (toException (userError "bad")) True
        withFailed fs = (newTaskGroup []) {groupFailed = fs}
    it "does not stop without a failure" $
      groupShouldStop (withFailed []) `shouldBe` False
    it "stops on one failure" $
      groupShouldStop (withFailed [fail1]) `shouldBe` True
    it "does not stop on an interrupt" $
      groupShouldStop (withFailed [interrupt1]) `shouldBe` False
    it "stops on an interrupt plus a failure" $
      groupShouldStop (withFailed [interrupt1, fail1]) `shouldBe` True
    it "does not stop on a handled failure" $
      groupShouldStop (withFailed [handled1]) `shouldBe` False
    it "a failed task wakes the waiter before the others finish" $ do
      gate <- newEmptyMVar
      withBackgroundExecutor
        ( \submit -> do
            bad <- submit (SubmitFlags False False) (throwIO (userError "bad") :: IO ())
            slow <- submit (SubmitFlags True False) (takeMVar gate)
            group <- awaitTaskGroup (\_ _ -> False) (newTaskGroup [("bad", bad), ("slow", slow)])
            map failedTaskId (groupFailed group) `shouldBe` ["bad"]
            map fst (groupPending group) `shouldBe` ["slow"]
            groupDone group `shouldBe` []
        )
    it "a handled failure waits for all tasks" $
      withBackgroundExecutor
        ( \submit -> do
            bad <- submit (SubmitFlags False False) (throwIO (userError "bad") :: IO ())
            slow <- submit (SubmitFlags False False) (threadDelay 100000)
            group <- awaitTaskGroup (\_ _ -> True) (newTaskGroup [("bad", bad), ("slow", slow)])
            map failedTaskId (groupFailed group) `shouldBe` ["bad"]
            map fst (groupPending group) `shouldBe` []
            groupDone group `shouldBe` ["slow"]
        )
  describe "commit" $ do
    let run outcome writes = do
          task <- mkTask "tid" []
          writeIORef (execTaskWrites task) writes
          put <- newIORef []
          finished <- newIORef []
          withBackgroundExecutor $ \submit ->
            commit
              (PregelRunner submit (\i ws -> modifyIORef' put ((i, ws) :)) (Just (\n -> modifyIORef' finished (n :))))
              task
              outcome
          (,) <$> readIORef put <*> readIORef finished
    it "hands the writes of a successful task to the write function" $ do
      (put, finished) <- run (Completed ()) [("value", Aeson.toJSON (2 :: Int))]
      put `shouldBe` [("tid", [("value", Aeson.toJSON (2 :: Int))])]
      finished `shouldBe` ["node"]
    it "gives a cancelled task an error write" $ do
      (put, _) <- run Cancelled [("value", Aeson.toJSON (2 :: Int))]
      map (map fst . snd) put `shouldBe` [["__error__"]]
    it "gives a task with only control writes a no-writes marker" $ do
      (put, _) <- run (Completed ()) [("__resume__", Aeson.Null)]
      map (map fst . snd) put `shouldBe` [["__resume__", noWritesChannel]]
    it "gives a task with no writes a no-writes marker" $ do
      (put, _) <- run (Completed ()) []
      put `shouldBe` [("tid", [(noWritesChannel, Aeson.Null)])]
    it "gives a failed task an error write" $ do
      (put, finished) <- run (Failed (toException (userError "bad"))) []
      map (map fst . snd) put `shouldBe` [["__error__"]]
      finished `shouldBe` []
    it "records an interrupt with the resume writes and no error" $ do
      let ex = toException (GraphInterrupt [Interrupt (Aeson.toJSON ("a" :: Text)) Nothing Nothing])
      (put, _) <- run (Failed ex) [("__resume__", Aeson.Null), ("value", Aeson.Null)]
      map (map fst . snd) put `shouldBe` [["__interrupt__", "__resume__"]]
  describe "tick" $ do
    it "cancels a sleeping sibling after the first failure" $ do
      cancelled <- newIORef False
      completed <- newIORef False
      sleeper <- mkTask "sleeper" []
      bad <- mkTask "bad" []
      let sleeping =
            sleeper
              { execTaskProc = \_ _ -> do
                  (threadDelay 1000000 >> writeIORef completed True)
                    `onException` writeIORef cancelled True
                  pure (NodeUpdate Aeson.Null)
              }
          failing = bad {execTaskProc = \_ _ -> throwIO (userError "I am bad"), execTaskRetryPolicies = []}
      result <- try $ withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\_ _ -> pure ()) Nothing
            opts = TickOptions Nothing [] True Nothing Nothing (\_ _ -> False)
        tick runner opts [sleeping, failing] (pure ())
      case result of
        Left e -> show (e :: IOException) `shouldSatisfy` isInfixOf "I am bad"
        Right _ -> expectationFailure "expected the failure to be re-raised"
      readIORef cancelled `shouldReturn` True
      readIORef completed `shouldReturn` False
    it "keeps the write of a finished task when a sibling raises" $ do
      put <- newIORef []
      one <- mkTask "one" []
      two <- mkTask "two" []
      writeIORef (execTaskWrites one) []
      let oneTask =
            one
              { execTaskProc = \_ _ -> pure (NodeUpdate (Aeson.toJSON (2 :: Int)))
              , execTaskRetryPolicies = []
              , execTaskWriters = [\v _ -> modifyIORef' (execTaskWrites one) (("value", v) :)]
              }
          twoTask =
            two
              { execTaskProc = \_ _ -> do
                  threadDelay 200000
                  throwIO (NodeConnectionError "I'm not good")
              , execTaskRetryPolicies = []
              }
      result <- try $ withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\i ws -> modifyIORef' put ((i, ws) :)) Nothing
            opts = TickOptions Nothing [] True Nothing Nothing (\_ _ -> False)
        tick runner opts [oneTask, twoTask] (pure ())
      case result of
        Left (NodeConnectionError m) -> m `shouldBe` "I'm not good"
        Right _ -> expectationFailure "expected the failure to be re-raised"
      committed <- readIORef put
      committed `shouldSatisfy` (("one", [("value", Aeson.toJSON (2 :: Int))]) `elem`)
      map (map fst . snd) (filter ((== "two") . fst) committed) `shouldBe` [["__error__"]]
    it "collects two interrupts and resumes them one by one" $ do
      put <- newIORef []
      finishedNodes <- newIORef (0 :: Int)
      let interrupting name micros val = do
            t <- mkTask name []
            pure
              t
                { execTaskProc = \_ _ -> do
                    threadDelay micros
                    modifyIORef' finishedNodes (+ 1)
                    throwIO (GraphInterrupt [Interrupt (Aeson.toJSON (val :: Text)) (Just name) Nothing])
                }
          step tasks =
            try $ withBackgroundExecutor $ \submit -> do
              let runner = PregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :)) Nothing
                  opts = TickOptions Nothing [] True Nothing Nothing (\_ _ -> False)
              tick runner opts tasks (pure ())
          values e = [interruptValue i | GraphInterrupt is <- [e], i <- is]
      a <- interrupting "ta" 10000 "a"
      b <- interrupting "tb" 100000 "b"
      -- The first run: both tasks interrupt, the slow one is not cancelled.
      r1 <- step [a, b]
      case r1 of
        Left e -> values e `shouldBe` [Aeson.toJSON ("a" :: Text), Aeson.toJSON ("b" :: Text)]
        Right _ -> expectationFailure "expected a combined interrupt"
      readIORef finishedNodes `shouldReturn` 2
      readIORef put `shouldReturn` [("tb", ["__interrupt__"]), ("ta", ["__interrupt__"])]
      -- Resumed one after the other: each answers and the step completes.
      let answering name = do
            t <- mkTask name []
            pure t {execTaskProc = \_ _ -> pure (NodeUpdate Aeson.Null)}
      ra <- answering "ta"
      r2 <- step [ra]
      either (\e -> expectationFailure (show (e :: GraphError))) (const (pure ())) r2
      rb <- answering "tb"
      r3 <- step [rb]
      either (\e -> expectationFailure (show (e :: GraphError))) (const (pure ())) r3
    it "retries one task twice while its sibling runs once" $ do
      oneCalls <- newIORef (0 :: Int)
      twoCalls <- newIORef (0 :: Int)
      put <- newIORef []
      one <- mkTask "one" []
      two <- mkTask "two" []
      pad <- newScratchpad 0 5 []
      _ <- nextInterrupt pad
      let policy = defaultRetryPolicy {retryMaxAttempts = 2, retryInitialInterval = 0, retryJitter = False}
          oneTask =
            one
              { execTaskProc = \_ _ -> modifyIORef' oneCalls (+ 1) >> pure (NodeUpdate (Aeson.toJSON (2 :: Int)))
              , execTaskRetryPolicies = []
              , execTaskWriters = [\v _ -> modifyIORef' (execTaskWrites one) (("value", v) :)]
              }
          twoTask =
            two
              { execTaskProc = \_ _ -> do
                  modifyIORef' twoCalls (+ 1)
                  throwIO (NodeConnectionError "I'm not good")
              , execTaskRetryPolicies = [policy]
              , execTaskScratchpad = Just pad
              }
      result <- try $ withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :)) Nothing
            opts = TickOptions Nothing [] True Nothing Nothing (\_ _ -> False)
        tick runner opts [oneTask, twoTask] (pure ())
      case result of
        Left (NodeConnectionError m) -> m `shouldBe` "I'm not good"
        Right _ -> expectationFailure "expected the second failure to be re-raised"
      readIORef oneCalls `shouldReturn` 1
      readIORef twoCalls `shouldReturn` 2
      readIORef (execTaskResuming twoTask) `shouldReturn` True
      readIORef (scratchpadInterruptCounter pad) `shouldReturn` 0
      readIORef put >>= (`shouldSatisfy` (("one", ["value"]) `elem`))
    it "cancels the long task when the step timeout expires" $ do
      cancelled <- newIORef False
      completed <- newIORef False
      put <- newIORef []
      let sleeper name micros = do
            t <- mkTask name []
            pure
              t
                { execTaskProc = \_ _ -> do
                    (threadDelay micros >> writeIORef completed True)
                      `onException` (if name == "long" then writeIORef cancelled True else pure ())
                    pure (NodeUpdate Aeson.Null)
                , execTaskRetryPolicies = []
                }
      long <- sleeper "long" 1500000
      short <- sleeper "short" 600000
      start <- getCurrentTime
      result <- try $ withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :)) Nothing
            opts = TickOptions (Just 1) [] True Nothing Nothing (\_ _ -> False)
        tick runner opts [long, short] (pure ())
      end <- getCurrentTime
      case result of
        Left e -> do
          ioeGetErrorType e `shouldBe` TimeExpired
          show e `shouldSatisfy` isInfixOf "Timed out"
        Right _ -> expectationFailure "expected a timeout failure"
      (realToFrac (diffUTCTime end start) :: Double) `shouldSatisfy` (< 1.4)
      readIORef cancelled `shouldReturn` True
      -- The task that finished before the deadline keeps its writes.
      map fst <$> readIORef put `shouldReturn` ["short"]
    it "runs two sleeping tasks of one step in under 3 seconds" $ do
      writes <- newIORef []
      finishedOrder <- newIORef []
      yields <- newIORef (0 :: Int)
      let sleeper name micros = do
            t <- mkTask name []
            pure
              t
                { execTaskProc = \_ _ -> do
                    threadDelay micros
                    modifyIORef' finishedOrder (name :)
                    pure (NodeUpdate (Aeson.toJSON [name]))
                , execTaskWriters = [\v _ -> modifyIORef' writes (v :)]
                }
      slow <- sleeper "slow" 2000000
      fast <- sleeper "fast" 1000000
      start <- getCurrentTime
      group <- withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\_ _ -> pure ()) Nothing
            opts = TickOptions Nothing [] True Nothing Nothing (\_ _ -> False)
        tick runner opts [slow, fast] (modifyIORef' yields (+ 1))
      end <- getCurrentTime
      (realToFrac (diffUTCTime end start) :: Double) `shouldSatisfy` (< 3)
      readIORef yields `shouldReturn` 2
      readIORef finishedOrder `shouldReturn` ["slow", "fast"]
      groupDone group `shouldBe` ["fast", "slow"]
      length <$> readIORef writes `shouldReturn` 2
    it "lets a handled failing task and a pending task both finish without raising" $ do
      completed <- newIORef False
      put <- newIORef []
      pendingTask <- mkTask "pending" []
      failing <- mkTask "handled" []
      let slow =
            pendingTask
              { execTaskProc = \_ _ -> do
                  threadDelay 200000
                  writeIORef completed True
                  pure (NodeUpdate Aeson.Null)
              }
          bad = failing {execTaskProc = \_ _ -> throwIO (userError "handled"), execTaskRetryPolicies = []}
      group <- withBackgroundExecutor $ \submit -> do
        let runner = PregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :)) Nothing
            opts = TickOptions Nothing [] True Nothing Nothing (\ident _ -> ident == "handled")
        tick runner opts [slow, bad] (pure ())
      readIORef completed `shouldReturn` True
      groupDone group `shouldBe` ["pending"]
      map failedHandled (groupFailed group) `shouldBe` [True]
      readIORef put >>= (`shouldSatisfy` (("handled", ["__error__"]) `elem`))
      readIORef put >>= (`shouldSatisfy` (("pending", [noWritesChannel]) `elem`))
