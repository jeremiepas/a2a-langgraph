{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Pregel.RunnerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar)
import Control.Exception (IOException, onException, throwIO, toException, try)
import Data.List (isInfixOf)
import Data.Aeson qualified as Aeson
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Control.Concurrent.STM (newTVarIO)
import System.Timeout (timeout)
import LangGraph.Interrupt (InterruptContext (..), interrupt)
import Data.Text (Text)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import LangGraph.Concurrency (WaitOutcome (..), submitAsync, waitAsync)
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
  , errorSourceNodeChannel
  , groupShouldStop
  , newPregelRunner
  , newTaskGroup
  , noWritesChannel
  , tick
  )
import LangGraph.Retry (NodeConnectionError (..), defaultRetryPolicy)
import LangGraph.Scratchpad (PregelScratchpad (..), newScratchpad, nextInterrupt)
import LangGraph.Errors (LangGraphError (ParentCommand))
import LangGraph.Types (CacheKey (..), Command (..), Goto (GotoNodes), GraphError (..), Interrupt (..), PathSegment (..), RetryPolicy (..), Value, configTags)
import LangGraph.Types.Config (defaultRunConfig)
import GHC.IO.Exception (IOErrorType (TimeExpired))
import System.IO.Error (ioeGetErrorType)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldMatchList, shouldReturn, shouldSatisfy)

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
      , execTaskInterruptContext = Nothing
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
              }
      tickTimeout opts `shouldBe` Just 1.5
      length (tickRetryPolicies opts) `shouldBe` 1
      tickReraise opts `shouldBe` True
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
                    , runnerNodeErrorHandlers = Map.fromList [("node", "handler")]
                    , runnerScheduleErrorHandler = Just (\t _ -> pure (Just t))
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
    let runWith configure outcome writes = do
          task <- mkTask "tid" []
          writeIORef (execTaskWrites task) writes
          put <- newIORef []
          finished <- newIORef []
          withBackgroundExecutor $ \submit ->
            commit
              ( configure
                  (newPregelRunner submit (\i ws -> modifyIORef' put ((i, ws) :)))
                    { runnerNodeFinished = Just (\n -> modifyIORef' finished (n :))
                    }
              )
              task
              outcome
          (,) <$> readIORef put <*> readIORef finished
        run = runWith id
        two = Aeson.toJSON (2 :: Int)
    it "hands the writes of a successful task to the write function" $ do
      (put, finished) <- run (Completed ()) [("value", two)]
      put `shouldBe` [("tid", [("value", two)])]
      finished `shouldBe` ["node"]
    it "does not report a hidden task as finished" $ do
      task <- mkTask "tid" []
      finished <- newIORef []
      withBackgroundExecutor $ \submit ->
        commit
          (newPregelRunner submit (\_ _ -> pure ())) {runnerNodeFinished = Just (\n -> modifyIORef' finished (n :))}
          task {execTaskConfig = defaultRunConfig {configTags = ["langsmith:hidden"]}}
          (Completed ())
      readIORef finished `shouldReturn` []
    it "gives a cancelled task an error write after the writes it has" $ do
      (put, _) <- run Cancelled [("value", two)]
      map (map fst . snd) put `shouldBe` [["value", "__error__"]]
    it "gives a task with only control writes a no-writes marker" $ do
      (put, _) <- run (Completed ()) [("__resume__", Aeson.Null)]
      map (map fst . snd) put `shouldBe` [["__resume__", noWritesChannel]]
    it "gives a task with no writes a no-writes marker" $ do
      (put, _) <- run (Completed ()) []
      put `shouldBe` [("tid", [(noWritesChannel, Aeson.Null)])]
    it "gives a failed task an error write after the writes it has" $ do
      (put, finished) <- run (Failed (toException (userError "bad"))) [("value", two)]
      map (map fst . snd) put `shouldBe` [["value", "__error__"]]
      finished `shouldBe` []
    it "names the source node of a failure routed to a node error handler" $ do
      let routed r = r {runnerNodeErrorHandlers = Map.fromList [("node", "handler")]}
      (put, _) <- runWith routed (Failed (toException (userError "bad"))) []
      map (map fst . snd) put `shouldBe` [["__error__", errorSourceNodeChannel]]
      map (lookup errorSourceNodeChannel . snd) put `shouldBe` [Just (Aeson.String "node")]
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
        let runner = newPregelRunner submit (\_ _ -> pure ())
            opts = TickOptions Nothing [] True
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
        let runner = newPregelRunner submit (\i ws -> modifyIORef' put ((i, ws) :))
            opts = TickOptions Nothing [] True
        tick runner opts [oneTask, twoTask] (pure ())
      case result of
        Left (NodeConnectionError m) -> m `shouldBe` "I'm not good"
        Right _ -> expectationFailure "expected the failure to be re-raised"
      committed <- readIORef put
      committed `shouldSatisfy` (("one", [("value", Aeson.toJSON (2 :: Int))]) `elem`)
      map (map fst . snd) (filter ((== "two") . fst) committed) `shouldBe` [["__error__"]]
    it "collects two interrupts and resumes them one by one" $ do
      -- A small loop over the runner: the tasks not finished yet are run again
      -- with the answers the caller has given so far, and call 'interrupt';
      -- the cleanup node is planned only once both tasks have finished.
      put <- newIORef []
      finished <- newIORef ([] :: [Text])
      answers <- newIORef (Map.empty :: Map.Map Text Value)
      cleanupSaw <- newIORef Nothing
      started <- newIORef (0 :: Int)
      let asking name micros val = do
            t <- mkTask name []
            given <- readIORef answers
            slot <- newTVarIO 0
            recorded <- newTVarIO (maybe [] pure (Map.lookup name given))
            let ctx =
                  InterruptContext
                    { interruptNamespace = name
                    , interruptAnswers = recorded
                    , interruptResumeById = Map.empty
                    , interruptAnswerSlot = slot
                    , interruptRecordAnswer = \vs -> modifyIORef' (execTaskWrites t) (("__resume__", Aeson.toJSON vs) :)
                    }
            pure
              t
                { execTaskProc = \_ _ -> do
                    modifyIORef' started (+ 1)
                    threadDelay micros
                    _ <- interrupt ctx (Aeson.toJSON (val :: Text))
                    pure (NodeUpdate Aeson.Null)
                , execTaskRetryPolicies = []
                }
          step tasks =
            try $ withBackgroundExecutor $ \submit -> do
              let record i ws = do
                    modifyIORef' put ((i, ws) :)
                    if "__interrupt__" `elem` map fst ws then pure () else modifyIORef' finished (i :)
                  runner = newPregelRunner submit record
              tick runner (TickOptions Nothing [] True) tasks (pure ())
          values e = [interruptValue i | GraphInterrupt is <- [e], i <- is]
          answerOf ident = do
            committed <- readIORef put
            pure [v | (i, ws) <- committed, i == ident, ("__resume__", v) <- ws]
          answer name v = modifyIORef' answers (Map.insert name (Aeson.String v))
          pending = do
            done <- readIORef finished
            pure [n | n <- ["ta", "tb"], n `notElem` done]
          cleanup = do
            ta <- answerOf "ta"
            tb <- answerOf "tb"
            writeIORef cleanupSaw (Just (ta, tb))
          runStep = do
            names <- pending
            tasks <- mapM (\n -> asking n (if n == "ta" then 10000 else 100000) n) names
            r <- step tasks
            case r of
              Left e -> pure (Just (values e))
              Right _ -> do
                remaining' <- pending
                if null remaining' then cleanup else pure ()
                pure Nothing
      -- The first step pauses with both interrupts; the slower task is not
      -- cancelled by the first interrupt.
      runStep `shouldReturn` Just [Aeson.String "ta", Aeson.String "tb"]
      readIORef started `shouldReturn` 2
      committed1 <- readIORef put
      map fst committed1 `shouldMatchList` ["ta", "tb"]
      map (map fst . snd) committed1 `shouldBe` [["__interrupt__"], ["__interrupt__"]]
      -- The first answer: "ta" completes with its resume write, "tb" pauses
      -- again, and the cleanup node does not run.
      answer "ta" "Resume #1"
      writeIORef put []
      runStep `shouldReturn` Just [Aeson.String "tb"]
      answerOf "ta" `shouldReturn` [Aeson.toJSON [Aeson.String "Resume #1"]]
      readIORef cleanupSaw `shouldReturn` Nothing
      -- The second answer: "tb" completes and only then does the cleanup node
      -- run, seeing both answers.
      answer "tb" "Resume #2"
      runStep `shouldReturn` Nothing
      readIORef cleanupSaw
        `shouldReturn` Just ([Aeson.toJSON [Aeson.String "Resume #1"]], [Aeson.toJSON [Aeson.String "Resume #2"]])
    it "persists an interrupt with the resume writes of its task" $ do
      put <- newIORef []
      t <- mkTask "ask" []
      slot <- newTVarIO 0
      recorded <- newTVarIO [Aeson.String "first answer"]
      let ctx =
            InterruptContext
              { interruptNamespace = "ask"
              , interruptAnswers = recorded
              , interruptResumeById = Map.empty
              , interruptAnswerSlot = slot
              , interruptRecordAnswer = \vs -> modifyIORef' (execTaskWrites t) (("__resume__", Aeson.toJSON vs) :)
              }
          asking =
            t
              { execTaskProc = \_ _ -> do
                  _ <- interrupt ctx (Aeson.String "first")
                  _ <- interrupt ctx (Aeson.String "second")
                  pure (NodeUpdate Aeson.Null)
              , execTaskRetryPolicies = []
              }
      r <- try $ withBackgroundExecutor $ \submit ->
        tick (newPregelRunner submit (\i ws -> modifyIORef' put ((i, ws) :))) (TickOptions Nothing [] True) [asking] (pure ())
      case r of
        Left e -> [interruptValue i | GraphInterrupt is <- [e], i <- is] `shouldBe` [Aeson.String "second"]
        Right _ -> expectationFailure "expected an interrupt"
      committed <- readIORef put
      map (map fst . snd) committed `shouldBe` [["__interrupt__", "__resume__"]]
      [v | (_, ws) <- committed, ("__resume__", v) <- ws] `shouldBe` [Aeson.toJSON [Aeson.String "first answer"]]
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
        let runner = newPregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :))
            opts = TickOptions Nothing [] True
        tick runner opts [oneTask, twoTask] (pure ())
      case result of
        Left (NodeConnectionError m) -> m `shouldBe` "I'm not good"
        Right _ -> expectationFailure "expected the second failure to be re-raised"
      readIORef oneCalls `shouldReturn` 1
      readIORef twoCalls `shouldReturn` 2
      readIORef (execTaskResuming twoTask) `shouldReturn` True
      readIORef (scratchpadInterruptCounter pad) `shouldReturn` 0
      readIORef put >>= (`shouldSatisfy` (("one", ["value"]) `elem`))
    it "re-asks the interrupts of a retried task from the first answer" $ do
      t <- mkTask "ask" []
      slot <- newTVarIO 0
      recorded <- newTVarIO [Aeson.String "answer 0"]
      seen <- newIORef []
      attempts <- newIORef (0 :: Int)
      let ctx =
            InterruptContext
              { interruptNamespace = "ask"
              , interruptAnswers = recorded
              , interruptResumeById = Map.empty
              , interruptAnswerSlot = slot
              , interruptRecordAnswer = \_ -> pure ()
              }
          policy = defaultRetryPolicy {retryMaxAttempts = 2, retryInitialInterval = 0, retryJitter = False}
          asking =
            t
              { execTaskProc = \_ _ -> do
                  answer <- interrupt ctx (Aeson.String "question")
                  modifyIORef' seen (answer :)
                  n <- atomicModifyIORef' attempts (\a -> (a + 1, a + 1))
                  -- The first attempt fails after its interrupt was answered.
                  if n == 1 then throwIO (NodeConnectionError "flaky") else pure (NodeUpdate Aeson.Null)
              , execTaskRetryPolicies = [policy]
              , execTaskInterruptContext = Just ctx
              }
      _ <- withBackgroundExecutor $ \submit ->
        tick (newPregelRunner submit (\_ _ -> pure ())) (TickOptions Nothing [] True) [asking] (pure ())
      readIORef attempts `shouldReturn` 2
      readIORef seen `shouldReturn` [Aeson.String "answer 0", Aeson.String "answer 0"]
    it "raises a parent command once its sibling has finished" $ do
      completed <- newIORef False
      sleeper <- mkTask "sleeper" []
      parent <- mkTask "parent" []
      let command = Command Nothing Nothing Nothing (GotoNodes ["elsewhere"])
          sleeping =
            sleeper
              { execTaskProc = \_ _ -> do
                  threadDelay 200000
                  writeIORef completed True
                  pure (NodeUpdate Aeson.Null)
              }
          bubbling = parent {execTaskProc = \_ _ -> throwIO (ParentCommand command), execTaskRetryPolicies = []}
      result <- try $ withBackgroundExecutor $ \submit ->
        tick (newPregelRunner submit (\_ _ -> pure ())) (TickOptions Nothing [] True) [sleeping, bubbling] (pure ())
      case result of
        Left (ParentCommand c) -> c `shouldBe` command
        Left other -> expectationFailure ("unexpected " <> show other)
        Right _ -> expectationFailure "expected the parent command to be raised"
      readIORef completed `shouldReturn` True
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
        let runner = newPregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :))
            opts = TickOptions (Just 1) [] True
        tick runner opts [long, short] (pure ())
      end <- getCurrentTime
      case result of
        Left e -> do
          ioeGetErrorType e `shouldBe` TimeExpired
          show e `shouldSatisfy` isInfixOf "Timed out"
        Right _ -> expectationFailure "expected a timeout failure"
      -- The long task is cut off: the step ends before its 1.5 seconds.
      (realToFrac (diffUTCTime end start) :: Double) `shouldSatisfy` (< 1.5)
      readIORef cancelled `shouldReturn` True
      -- The task that finished before the deadline keeps its writes, and the
      -- cancelled one is recorded with an error write.
      committed <- readIORef put
      lookup "short" committed `shouldBe` Just [noWritesChannel]
      lookup "long" committed `shouldBe` Just ["__error__"]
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
        let runner = newPregelRunner submit (\_ _ -> pure ())
            opts = TickOptions Nothing [] True
        tick runner opts [slow, fast] (modifyIORef' yields (+ 1))
      end <- getCurrentTime
      (realToFrac (diffUTCTime end start) :: Double) `shouldSatisfy` (< 3)
      readIORef yields `shouldReturn` 2
      readIORef finishedOrder `shouldReturn` ["slow", "fast"]
      groupDone group `shouldBe` ["fast", "slow"]
      length <$> readIORef writes `shouldReturn` 2
    it "runs the error handler in the same step and lets a pending task finish without raising" $ do
      completed <- newIORef False
      handlerRan <- newIORef Nothing
      put <- newIORef []
      pendingTask <- mkTask "pending" []
      failing <- mkTask "handled" []
      handlerTask <- mkTask "handler-task" []
      let slow =
            pendingTask
              { execTaskProc = \_ _ -> do
                  threadDelay 300000
                  writeIORef completed True
                  pure (NodeUpdate Aeson.Null)
              }
          bad =
            failing
              { execTaskName = "flaky"
              , execTaskProc = \_ _ -> throwIO (userError "handled")
              , execTaskRetryPolicies = []
              }
          handler err =
            handlerTask
              { execTaskName = "recover"
              , execTaskProc = \_ _ -> do
                  -- The sibling is still running: the handler runs in this tick.
                  pendingDone <- readIORef completed
                  writeIORef handlerRan (Just (pendingDone, show err))
                  pure (NodeUpdate Aeson.Null)
              }
      group <- withBackgroundExecutor $ \submit -> do
        let runner =
              (newPregelRunner submit (\i ws -> modifyIORef' put ((i, map fst ws) :)))
                { runnerNodeErrorHandlers = Map.fromList [("flaky", "recover")]
                , runnerScheduleErrorHandler = Just (\_ err -> pure (Just (handler err)))
                }
        tick runner (TickOptions Nothing [] True) [slow, bad] (pure ())
      readIORef completed `shouldReturn` True
      readIORef handlerRan >>= (`shouldSatisfy` maybe False (\(pendingDone, msg) -> not pendingDone && "handled" `isInfixOf` msg))
      groupDone group `shouldMatchList` ["pending", "handler-task"]
      map failedHandled (groupFailed group) `shouldBe` [True]
      committed <- readIORef put
      lookup "handled" committed `shouldBe` Just ["__error__", errorSourceNodeChannel]
      lookup "handler-task" committed `shouldBe` Just [noWritesChannel]
      lookup "pending" committed `shouldBe` Just [noWritesChannel]
    it "raises the failure of the error handler itself" $ do
      failing <- mkTask "handled" []
      handlerTask <- mkTask "handler-task" []
      let bad = failing {execTaskName = "flaky", execTaskProc = \_ _ -> throwIO (userError "first"), execTaskRetryPolicies = []}
          handler = handlerTask {execTaskName = "recover", execTaskProc = \_ _ -> throwIO (userError "handler failed"), execTaskRetryPolicies = []}
      result <- try $ withBackgroundExecutor $ \submit -> do
        let runner =
              (newPregelRunner submit (\_ _ -> pure ()))
                { runnerNodeErrorHandlers = Map.fromList [("flaky", "recover")]
                , runnerScheduleErrorHandler = Just (\_ _ -> pure (Just handler))
                }
        tick runner (TickOptions Nothing [] True) [bad] (pure ())
      case result of
        Left e -> show (e :: IOException) `shouldSatisfy` isInfixOf "handler failed"
        Right _ -> expectationFailure "expected the handler failure to be raised"
    it "raises the interrupts before the timeout when both happen" $ do
      asking <- mkTask "ask" []
      long <- mkTask "long" []
      let ask = asking {execTaskProc = \_ _ -> throwIO (GraphInterrupt [Interrupt (Aeson.String "q") Nothing Nothing]), execTaskRetryPolicies = []}
          sleeping = long {execTaskProc = \_ _ -> threadDelay 5000000 >> pure (NodeUpdate Aeson.Null), execTaskRetryPolicies = []}
      result <- try $ withBackgroundExecutor $ \submit ->
        tick (newPregelRunner submit (\_ _ -> pure ())) (TickOptions (Just 0.2) [] True) [ask, sleeping] (pure ())
      case result of
        Left e -> [interruptValue i | GraphInterrupt is <- [e], i <- is] `shouldBe` [Aeson.String "q"]
        Right _ -> expectationFailure "expected the interrupt"
  describe "tick exception safety" $ do
    let sleeping cancelled = do
          t <- mkTask "sleeper" []
          pure
            t
              { execTaskProc = \_ _ -> do
                  threadDelay 5000000 `onException` writeIORef cancelled True
                  pure (NodeUpdate Aeson.Null)
              , execTaskRetryPolicies = []
              }
        -- A runner with no executor scope around it, so only 'tick' can
        -- cancel the tasks it started.
        bareRunner = newPregelRunner (\_ action -> submitAsync action) (\_ _ -> pure ())
    it "cancels its tasks when the tick itself is cancelled" $ do
      cancelled <- newIORef False
      task <- sleeping cancelled
      start <- getCurrentTime
      r <- timeout 100000 (tick bareRunner (TickOptions Nothing [] True) [task] (pure ()))
      end <- getCurrentTime
      isNothing r `shouldBe` True
      readIORef cancelled `shouldReturn` True
      (realToFrac (diffUTCTime end start) :: Double) `shouldSatisfy` (< 2)
    it "cancels its tasks when the yield callback throws" $ do
      cancelled <- newIORef False
      task <- sleeping cancelled
      quick <- mkTask "quick" []
      r <- try (tick bareRunner (TickOptions Nothing [] True) [task, quick {execTaskRetryPolicies = []}] (throwIO (userError "yield failed")))
      case r of
        Left e -> show (e :: IOException) `shouldSatisfy` isInfixOf "yield failed"
        Right _ -> expectationFailure "expected the yield failure"
      readIORef cancelled `shouldReturn` True
