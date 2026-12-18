-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
{-# LANGUAGE RankNTypes #-}

-- | The runner of the concurrent tasks of one step.
module LangGraph.Pregel.Runner
  ( PregelExecutableTask (..)
  , TickOptions (..)
  , PregelRunner (..)
  , FailedTask (..)
  , TaskGroup (..)
  , newTaskGroup
  , groupShouldStop
  , awaitNextTask
  , awaitTaskGroup
  , noWritesChannel
  , commit
  , tick
  ) where

import Control.Concurrent.Async (cancel)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO)
import Data.Maybe (isJust)
import Data.Aeson qualified as Aeson
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Serde.Types (errorChannel, interruptChannel, resumeChannel, scheduledChannel)
import Data.Time.Clock (NominalDiffTime)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (..))
import System.Timeout (timeout)
import LangGraph.Concurrency (AsyncHandle (..), WaitOutcome (..), waitAny, waitOutcome)
import LangGraph.Errors (LangGraphError (..))
import LangGraph.Pregel.Call (Call)
import LangGraph.Pregel.Executor (SubmitFlags (..))
import LangGraph.Pregel.Node (NodeBody, NodeResult (..), NodeWriter, nodeResultWrites)
import LangGraph.Retry (RetryHooks (..), runWithRetry)
import LangGraph.Scratchpad (PregelScratchpad (..))
import LangGraph.Types
  ( CacheKey
  , GraphError (..)
  , Interrupt (..)
  , PathSegment
  , RetryPolicy (..)
  , RunConfig
  , Value
  )

-- | A task of a step that is ready to run: the node to call, its input, the
-- writes it has produced so far and the policies that govern it. It mirrors the
-- Python @PregelExecutableTask@.
data PregelExecutableTask = PregelExecutableTask
  { -- | The name of the node the task runs.
    execTaskName :: Text
  , -- | The input of the node.
    execTaskInput :: Value
  , -- | The body of the node.
    execTaskProc :: NodeBody
  , -- | The writes the task has produced; the body and its writers append to it.
    execTaskWrites :: IORef [(Text, Value)]
  , -- | The run configuration the task runs under.
    execTaskConfig :: RunConfig
  , -- | The channels that triggered the task.
    execTaskTriggers :: [Text]
  , -- | The retry policies of the task, tried in order.
    execTaskRetryPolicies :: [RetryPolicy]
  , -- | The cache key of the task, or 'Nothing' when it is not cached.
    execTaskCacheKey :: Maybe CacheKey
  , -- | The identifier of the task.
    execTaskId :: Text
  , -- | The path of the task in the graph.
    execTaskPath :: [PathSegment]
  , -- | The writers that turn the node result into channel writes.
    execTaskWriters :: [NodeWriter]
  , -- | The names of the subgraphs the task calls directly.
    execTaskSubgraphs :: [Text]
  , -- | The scratchpad of the task, whose interrupt counter is reset before a
    --   retry; 'Nothing' when the task has none.
    execTaskScratchpad :: Maybe PregelScratchpad
  , -- | Whether the task is resuming; set before each retry.
    execTaskResuming :: IORef Bool
  }

-- | The options of one tick of the runner. They mirror the arguments of
-- @PregelRunner.tick@.
data TickOptions = TickOptions
  { -- | The timeout of the whole step, or 'Nothing' for none.
    tickTimeout :: Maybe NominalDiffTime
  , -- | The retry policies used by a task that carries none of its own.
    tickRetryPolicies :: [RetryPolicy]
  , -- | Whether the first failure is re-raised once the tasks have stopped.
    tickReraise :: Bool
  , -- | An action that returns when the loop has something to deliver, so the
    --   runner can give control back before every task has finished.
    tickGetWaiter :: Maybe (IO ())
  , -- | How a call made by a task is scheduled as a new task of the step, given
    --   the calling task, the index of the call and the call; 'Nothing' when
    --   the call needs no new task.
    tickScheduleTask :: Maybe (PregelExecutableTask -> Int -> Call -> IO (Maybe PregelExecutableTask))
  , -- | Whether a node error handler has taken over the failure of a task, given
    --   the identifier of the task and its failure. A handled failure leaves the
    --   other tasks running and is not re-raised; the handler task runs in the
    --   next step.
    tickIsHandled :: Text -> SomeException -> Bool
  }

-- | The runner of the tasks of a step, with the functions it uses to start a
-- task, to record its writes and to report that it finished.
data PregelRunner = PregelRunner
  { -- | Start an action in the background executor and return its handle.
    runnerSubmit :: forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)
  , -- | Hand the writes of a task, under its identifier, to the checkpoint
    --   write function.
    runnerPutWrites :: Text -> [(Text, Value)] -> IO ()
  , -- | Called with the name of a node when one of its tasks has finished.
    runnerNodeFinished :: Maybe (Text -> IO ())
  }

-- | A task of the group that failed: its identifier, the failure and whether a
-- node error handler has taken the failure over.
data FailedTask = FailedTask
  { -- | The identifier of the task.
    failedTaskId :: Text
  , -- | The failure the task raised.
    failedError :: SomeException
  , -- | Whether a node error handler has taken the failure over.
    failedHandled :: Bool
  }
  deriving (Show)

-- | The tasks of one step, in three sets, replacing the Python @FuturesDict@: the
-- tasks still running, the tasks that finished without failing (a cancelled task
-- is one of them) and the tasks that failed.
data TaskGroup = TaskGroup
  { -- | The tasks still running, with their handles.
    groupPending :: [(Text, AsyncHandle ())]
  , -- | The identifiers of the tasks that finished without failing.
    groupDone :: [Text]
  , -- | The tasks that failed, in the order the failures were seen.
    groupFailed :: [FailedTask]
  }

-- | A group whose tasks are all pending.
newTaskGroup :: [(Text, AsyncHandle ())] -> TaskGroup
newTaskGroup pending = TaskGroup {groupPending = pending, groupDone = [], groupFailed = []}

-- | Whether the runner must stop waiting for the other tasks: a task failed with
-- an error that is neither an interrupt or another bubble-up signal nor taken
-- over by a node error handler. It follows @_should_stop_others@.
groupShouldStop :: TaskGroup -> Bool
groupShouldStop group = any stops (groupFailed group)
  where
    stops f = not (failedHandled f) && not (isBubbleUp (failedError f))

-- | Whether an exception is an interrupt or another bubble-up signal.
isBubbleUp :: SomeException -> Bool
isBubbleUp e =
  maybe False isInterrupt (fromException e) || maybe False isParentCommand (fromException e)
  where
    isInterrupt (GraphInterrupt _) = True
    isInterrupt _ = False
    isParentCommand (ParentCommand _) = True
    isParentCommand _ = False

-- | Whether an exception is an asynchronous one, such as the cancellation of a
-- task; it is never retried.
isAsync :: SomeException -> Bool
isAsync e = isJust (fromException e :: Maybe SomeAsyncException)

-- | Wait until one pending task finishes and move it to the done or the failed
-- set; the function tells whether a failure has been handled. A group with no
-- pending task is returned unchanged.
awaitNextTask :: (Text -> SomeException -> Bool) -> TaskGroup -> IO TaskGroup
awaitNextTask _ group@TaskGroup {groupPending = []} = pure group
awaitNextTask handled group = do
  (_, _, group') <- awaitNextOutcome handled group
  pure group'

-- | Like 'awaitNextTask', for a group with a pending task, and also returning
-- the identifier of the task that finished and its outcome.
awaitNextOutcome :: (Text -> SomeException -> Bool) -> TaskGroup -> IO (Text, WaitOutcome (), TaskGroup)
awaitNextOutcome handled group = do
  (finished, outcome) <- waitAny (map snd (groupPending group))
  let isFinished = (== handleAsync finished) . handleAsync . snd
      (ours, rest) = span' isFinished (groupPending group)
      ident = maybe "" fst (safeHead ours)
      group' = group {groupPending = rest}
  let group'' = case outcome of
        Failed err ->
          group' {groupFailed = groupFailed group' ++ [FailedTask ident err (handled ident err)]}
        _ -> group' {groupDone = groupDone group' ++ [ident]}
  pure (ident, outcome, group'')
  where
    span' p xs = (filter p xs, filter (not . p) xs)
    safeHead (x : _) = Just x
    safeHead [] = Nothing

-- | Wait for the tasks of the group until none is pending or 'groupShouldStop'
-- holds. A failure that stops the others gives control back at once, with the
-- other tasks still pending; a handled failure and an interrupt do not.
awaitTaskGroup :: (Text -> SomeException -> Bool) -> TaskGroup -> IO TaskGroup
awaitTaskGroup handled group
  | null (groupPending group) || groupShouldStop group = pure group
  | otherwise = awaitNextTask handled group >>= awaitTaskGroup handled

-- | Run the tasks of one step concurrently. Every task is submitted to the
-- runner at once; the yield callback is called each time a task finishes, in the
-- order the tasks finish, which need not be the order they started. The function
-- returns the group once no task is pending or a failure that stops the others
-- has been seen. In the second case the tasks still pending are cancelled and
-- awaited, and when 'tickReraise' is set the first failure is re-raised. It
-- follows @PregelRunner.tick@.
tick :: PregelRunner -> TickOptions -> [PregelExecutableTask] -> IO () -> IO TaskGroup
tick runner opts tasks yield = do
  startTime <- getMonotonicTimeNSec
  pending <- mapM start tasks
  (group, timedOut) <- loop startTime (newTaskGroup pending)
  stopOthers timedOut group
  where
    -- The microseconds left before the deadline of the step, or 'Nothing' when
    -- the step has no timeout.
    remaining startTime = case tickTimeout opts of
      Nothing -> pure Nothing
      Just limit -> do
        now <- getMonotonicTimeNSec
        let elapsed = fromIntegral (now - startTime) `div` 1000 :: Integer
            total = ceiling (realToFrac limit * (1000000 :: Double)) :: Integer
        pure (Just (fromInteger (max 0 (total - elapsed)) :: Int))
    -- The executor never re-raises: 'stopOthers' re-raises the first failure that
    -- is not handled, and a handled failure must not reach the caller.
    flags = SubmitFlags {cancelOnExit = False, reraiseOnExit = False}
    start task = do
      handle <- runnerSubmit runner flags (runTask (tickRetryPolicies opts) task)
      pure (execTaskId task, handle)
    loop startTime group
      | null (groupPending group) || groupShouldStop group = pure (group, False)
      | otherwise = do
          left <- remaining startTime
          next <- case left of
            Nothing -> Just <$> awaitNextOutcome (tickIsHandled opts) group
            Just micros -> timeout micros (awaitNextOutcome (tickIsHandled opts) group)
          case next of
            -- The deadline of the step has passed with tasks still pending.
            Nothing -> pure (group, True)
            Just (ident, outcome, group') -> do
              -- Each finished task has its writes committed at once; an
              -- interrupt is persisted here and does not stop the siblings.
              mapM_ (\task -> commit runner task outcome) (filter ((== ident) . execTaskId) tasks)
              yield
              loop startTime group'
    -- The first-failure rule: cancel the tasks still pending, wait for their
    -- cancellation, then re-raise the first failure that stopped the others. On
    -- a timeout the same cancellation runs and a timeout failure is raised.
    stopOthers timedOut group = do
      let pending = map snd (groupPending group)
      mapM_ (cancel . handleAsync) pending
      mapM_ waitOutcome pending
      let group' =
            group
              { groupPending = []
              , groupDone = groupDone group ++ map fst (groupPending group)
              }
          firstFailure = [failedError f | f <- groupFailed group, not (failedHandled f), not (isBubbleUp (failedError f))]
      case firstFailure of
        _ | timedOut -> throwIO (IOError Nothing TimeExpired "" "Timed out" Nothing Nothing)
        err : _ | tickReraise opts && groupShouldStop group -> throwIO err
        _
          -- No failure stopped the step: every task has finished, so the
          -- interrupts are raised as one.
          | tickReraise opts && not (null interrupts) -> throwIO (GraphInterrupt interrupts)
          | otherwise -> pure group'
          where
            interrupts =
              concat
                [ is
                | f <- groupFailed group
                , Just (GraphInterrupt is) <- [fromException (failedError f)]
                ]

-- | The channel of the marker recorded for a task that finished with no writes
-- of its own (the Python @NO_WRITES@).
noWritesChannel :: Text
noWritesChannel = "__no_writes__"

-- | Hand the writes of a finished task to the checkpoint write function, as the
-- Python @PregelRunner.commit@ does:
--
-- * a cancelled task loses its writes and gets an error write;
-- * a task that raised an interrupt gets the interrupt and its resume writes;
-- * a task that raised another bubble-up signal gets nothing, the signal being
--   raised later;
-- * a task that failed gets an error write;
-- * a task that succeeded gets its writes, or a no-writes marker when it has
--   none or only control writes, and the node-finished callback is called.
commit :: PregelRunner -> PregelExecutableTask -> WaitOutcome () -> IO ()
commit runner task outcome = case outcome of
  Cancelled -> do
    writeIORef (execTaskWrites task) []
    put [(errorChannel, Aeson.String "cancelled")]
  Failed err -> case fromException err of
    Just (GraphInterrupt interrupts)
      | not (null interrupts) -> do
          writes <- readIORef (execTaskWrites task)
          put ((interruptChannel, Aeson.toJSON (map interruptJson interrupts)) : filter ((== resumeChannel) . fst) writes)
      | otherwise -> pure ()
    _
      | isBubbleUp err -> pure ()
      | otherwise -> put [(errorChannel, Aeson.String (Text.pack (show err)))]
  Completed () -> do
    mapM_ ($ execTaskName task) (runnerNodeFinished runner)
    writes <- readIORef (execTaskWrites task)
    let writes'
          | all ((`elem` controlChannels) . fst) writes = writes ++ [(noWritesChannel, Aeson.Null)]
          | otherwise = writes
    put writes'
  where
    put = runnerPutWrites runner (execTaskId task)
    controlChannels = [errorChannel, scheduledChannel, interruptChannel, resumeChannel]
    interruptJson i =
      Aeson.object ["value" Aeson..= interruptValue i, "id" Aeson..= interruptId i]

-- | Run the body of a task on its input, then hand each update it returned to
-- the writers of the task. The whole attempt runs under the retry policies of
-- the task, or the given default ones when the task has none, through
-- 'runWithRetry': before each attempt the writes of the failed attempt are
-- cleared, and before each retry the task is marked as resuming and its
-- interrupt counter is reset. An interrupt or another bubble-up signal is never
-- retried. It follows the per-task call of @run_with_retry@ in @tick@.
runTask :: [RetryPolicy] -> PregelExecutableTask -> IO ()
runTask defaults task = runWithRetry hooks policies attempt
  where
    policies =
      [ p {retryOn = \e -> not (isBubbleUp e) && not (isAsync e) && retryOn p e}
      | p <- if null (execTaskRetryPolicies task) then defaults else execTaskRetryPolicies task
      ]
    hooks =
      RetryHooks
        { retryBeforeAttempt = \_ -> pure ()
        , retryBeforeRetry = do
            writeIORef (execTaskResuming task) True
            mapM_ (\pad -> writeIORef (scratchpadInterruptCounter pad) 0) (execTaskScratchpad task)
        , retryClearWrites = writeIORef (execTaskWrites task) []
        }
    attempt = do
      result <- execTaskProc task (execTaskInput task) (execTaskConfig task)
      mapM_
        (\update -> mapM_ (\w -> w update (execTaskConfig task)) (execTaskWriters task))
        [v | NodeUpdate v <- nodeResultWrites result]
