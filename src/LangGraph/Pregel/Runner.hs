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
--
-- 'tick' and 'commit' are the operations the Pregel loop uses. 'TaskGroup',
-- 'FailedTask', 'newTaskGroup', 'groupShouldStop', 'awaitNextTask' and
-- 'awaitTaskGroup' are the bookkeeping 'tick' is built on (the Python
-- @FuturesDict@); they are exported so their stop rule can be tested on its
-- own, and are not meant to be called by the loop.
module LangGraph.Pregel.Runner
  ( PregelExecutableTask (..)
  , TickOptions (..)
  , PregelRunner (..)
  , newPregelRunner
  , FailedTask (..)
  , TaskGroup (..)
  , newTaskGroup
  , groupShouldStop
  , awaitNextTask
  , awaitTaskGroup
  , noWritesChannel
  , errorSourceNodeChannel
  , routesToErrorHandler
  , commit
  , tick
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, interruptible, mask_, onException, throwIO)
import Data.Maybe (isJust, isNothing)
import Data.Aeson qualified as Aeson
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Serde.Types (errorChannel, interruptChannel, resumeChannel)
import Data.Time.Clock (NominalDiffTime)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (..))
import System.Timeout (timeout)
import LangGraph.Concurrency (AsyncHandle (..), WaitOutcome (..), cancelHandles, waitAny, waitOutcome)
import LangGraph.Errors (LangGraphError (..), isBubbleUp)
import LangGraph.Pregel.Executor (SubmitFlags (..))
import LangGraph.Pregel.Node (NodeBody, NodeResult (..), NodeWriter, nodeResultWrites)
import LangGraph.Retry (RetryHooks (..), runWithRetry)
import LangGraph.Interrupt (InterruptContext (..))
import LangGraph.Scratchpad (PregelScratchpad (..))
import Control.Concurrent.STM (atomically, writeTVar)
import LangGraph.Types
  ( CacheKey
  , GraphError (..)
  , Interrupt (..)
  , PathSegment
  , RetryPolicy (..)
  , RunConfig (..)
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
  , -- | The context through which the node of the task calls 'interrupt', or
    --   'Nothing' when the task has none. Its answer slot is the counter
    --   'interrupt' numbers the interrupts of the task with, so it is reset to
    --   @0@ before a retry, together with the scratchpad's interrupt counter:
    --   the retried attempt asks its interrupts again from the first one and
    --   gets the same answers.
    execTaskInterruptContext :: Maybe InterruptContext
  }

-- | The options of one tick of the runner. They mirror the @reraise@,
-- @timeout@ and @retry_policy@ arguments of @PregelRunner.tick@. The Python
-- @get_waiter@ and @schedule_task@ arguments are not options of this runner:
-- they are added by the Pregel loop and the streaming layer, which own the
-- waiter and the scheduling of a task's calls.
data TickOptions = TickOptions
  { -- | The timeout of the whole step, or 'Nothing' for none.
    tickTimeout :: Maybe NominalDiffTime
  , -- | The retry policies used by a task that carries none of its own.
    tickRetryPolicies :: [RetryPolicy]
  , -- | Whether a failure, or the interrupts of the step, are raised once the
    --   tasks have stopped.
    tickReraise :: Bool
  }

-- | The runner of the tasks of a step, with the functions it uses to start a
-- task, to record its writes and to report that it finished, and the node error
-- handlers of the graph. It mirrors the Python @PregelRunner@.
data PregelRunner = PregelRunner
  { -- | Start an action in the background executor and return its handle.
    runnerSubmit :: forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)
  , -- | Hand the writes of a task, under its identifier, to the checkpoint
    --   write function.
    runnerPutWrites :: Text -> [(Text, Value)] -> IO ()
  , -- | Called with the name of a node when one of its tasks has finished,
    --   unless the task carries the hidden tag.
    runnerNodeFinished :: Maybe (Text -> IO ())
  , -- | The node error handlers: the name of the handler node of each node
    --   whose failures it takes over (the Python @node_error_handler_map@).
    runnerNodeErrorHandlers :: Map Text Text
  , -- | Build the handler task of a failed task, given the task and its
    --   failure; 'Nothing' when no handler task is to run. The handler task
    --   runs in the same tick (the Python @schedule_error_handler@).
    runnerScheduleErrorHandler :: Maybe (PregelExecutableTask -> SomeException -> IO (Maybe PregelExecutableTask))
  }

-- | A runner with the given submit and write functions, no node-finished
-- callback and no node error handler.
newPregelRunner ::
  (forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)) ->
  (Text -> [(Text, Value)] -> IO ()) ->
  PregelRunner
newPregelRunner submit putWrites =
  PregelRunner
    { runnerSubmit = submit
    , runnerPutWrites = putWrites
    , runnerNodeFinished = Nothing
    , runnerNodeErrorHandlers = Map.empty
    , runnerScheduleErrorHandler = Nothing
    }

-- | Whether the failure of a task goes to a node error handler: its node has a
-- handler and is not itself a handler node. It follows
-- @_should_route_to_error_handler@.
routesToErrorHandler :: PregelRunner -> PregelExecutableTask -> Bool
routesToErrorHandler runner task =
  Map.member name handlers && name `notElem` Map.elems handlers
  where
    name = execTaskName task
    handlers = runnerNodeErrorHandlers runner

-- | Whether a failure of a task is taken over by a node error handler: the task
-- routes to a handler and the failure is not a bubble-up signal.
handledBy :: PregelRunner -> PregelExecutableTask -> SomeException -> Bool
handledBy runner task err = routesToErrorHandler runner task && not (isBubbleUp err)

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
      ident = maybe "" fst (safeHead (filter isFinished (groupPending group)))
      group' = group {groupPending = filter (not . isFinished) (groupPending group)}
  pure (ident, outcome, record handled ident outcome group')
  where
    safeHead (x : _) = Just x
    safeHead [] = Nothing

-- | Record how a task ended: a failure goes to the failed set, a completion or
-- a cancellation to the done set.
record :: (Text -> SomeException -> Bool) -> Text -> WaitOutcome () -> TaskGroup -> TaskGroup
record handled ident outcome group = case outcome of
  Failed err -> group {groupFailed = groupFailed group ++ [FailedTask ident err (handled ident err)]}
  _ -> group {groupDone = groupDone group ++ [ident]}

-- | Wait for the tasks of the group until none is pending or 'groupShouldStop'
-- holds. A failure that stops the others gives control back at once, with the
-- other tasks still pending; a handled failure and an interrupt do not.
awaitTaskGroup :: (Text -> SomeException -> Bool) -> TaskGroup -> IO TaskGroup
awaitTaskGroup handled group
  | null (groupPending group) || groupShouldStop group = pure group
  | otherwise = awaitNextTask handled group >>= awaitTaskGroup handled

-- | Run the tasks of one step concurrently. It follows @PregelRunner.tick@.
--
-- Every task is submitted to the runner at once; each task is committed with
-- 'commit' as it finishes, and the yield callback is then called, in the order
-- the tasks finish, which need not be the order they started.
--
-- A failure of a task whose node has an error handler (see
-- 'routesToErrorHandler') is taken over: it does not stop the other tasks, is
-- never re-raised, and the handler task built by 'runnerScheduleErrorHandler'
-- is started at once and runs in the same tick, alongside the tasks still
-- running.
--
-- The function returns the group once no task is pending, a failure that stops
-- the others has been seen, or the step timeout has expired. In the last two
-- cases the tasks still pending are cancelled and awaited, and each of them is
-- committed with the outcome it ended with (usually a cancellation, which
-- records an error write). Then, as @_panic_or_proceed@ does:
--
-- * when 'tickReraise' is set, the first failure that is neither handled nor a
--   bubble-up signal is raised;
-- * otherwise, when 'tickReraise' is set, the first bubble-up signal that is
--   not an interrupt (such as a command addressed to a parent graph) is
--   raised; it did not stop the other tasks;
-- * otherwise, when 'tickReraise' is set and tasks interrupted, their
--   interrupts are raised as one 'GraphInterrupt';
-- * otherwise, when the step timed out, an 'IOException' of type
--   'TimeExpired' with the message @Timed out@ is raised (the Python
--   @TimeoutError@), whatever 'tickReraise' says.
--
-- The function is exception-safe: when the thread running it receives an
-- asynchronous exception, or the write function or the yield callback throws,
-- every task the tick started is cancelled and awaited before the exception
-- propagates, so no task outlives the tick.
tick :: PregelRunner -> TickOptions -> [PregelExecutableTask] -> IO () -> IO TaskGroup
tick runner opts tasks yield = do
  started <- newIORef []
  let -- The handle is recorded in the same masked region that submits the
      -- task, so an exception cannot leave a running task unrecorded. The task
      -- itself runs unmasked.
      submitTask task = mask_ $ do
        handle <- runnerSubmit runner flags (interruptible (runTask (tickRetryPolicies opts) task))
        modifyIORef' started (handle :)
        pure (execTaskId task, handle)
      body = do
        startTime <- getMonotonicTimeNSec
        pending <- mapM submitTask tasks
        let known = Map.fromList [(execTaskId t, t) | t <- tasks]
        (group, known', timedOut) <- loop submitTask startTime known (newTaskGroup pending)
        finish known' timedOut group
  body `onException` (readIORef started >>= cancelHandles)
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
    -- The executor never re-raises: 'finish' re-raises the first failure that
    -- is not handled, and a handled failure must not reach the caller.
    flags = SubmitFlags {cancelOnExit = False, reraiseOnExit = False}
    handledIn known ident err = maybe False (\t -> handledBy runner t err) (Map.lookup ident known)
    loop submitTask startTime known group
      | null (groupPending group) || groupShouldStop group = pure (group, known, False)
      | otherwise = do
          left <- remaining startTime
          let next = awaitNextOutcome (handledIn known) group
          result <- case left of
            Nothing -> Just <$> next
            Just micros -> timeout micros next
          case result of
            -- The deadline of the step has passed with tasks still pending.
            Nothing -> pure (group, known, True)
            Just (ident, outcome, group') -> do
              -- Each finished task has its writes committed at once; an
              -- interrupt is persisted here and does not stop the siblings.
              let task = Map.lookup ident known
              mapM_ (\t -> commit runner t outcome) task
              (known', group'') <- case (task, outcome) of
                (Just t, Failed err) | handledBy runner t err -> scheduleHandler submitTask known group' t err
                _ -> pure (known, group')
              yield
              loop submitTask startTime known' group''
    -- A failure taken over by a node error handler: the handler task, if any,
    -- joins the tasks of this tick.
    scheduleHandler submitTask known group task err = case runnerScheduleErrorHandler runner of
      Nothing -> pure (known, group)
      Just schedule ->
        schedule task err >>= \case
          Nothing -> pure (known, group)
          Just handler -> do
            entry <- submitTask handler
            pure
              ( Map.insert (execTaskId handler) handler known
              , group {groupPending = groupPending group ++ [entry]}
              )
    -- The first-failure and timeout rules: cancel the tasks still pending,
    -- wait for them and commit each with how it ended, then raise as
    -- @_panic_or_proceed@ does.
    finish known timedOut group = do
      let pending = groupPending group
      cancelHandles (map snd pending)
      stopped <- mapM (\(ident, h) -> (,) ident <$> waitOutcome h) pending
      mapM_ (\(ident, outcome) -> mapM_ (\t -> commit runner t outcome) (Map.lookup ident known)) stopped
      let group' =
            foldl
              (\g (ident, outcome) -> record (handledIn known) ident outcome g)
              group {groupPending = []}
              stopped
          unhandled = [failedError f | f <- groupFailed group', not (failedHandled f)]
          failures = filter (not . isBubbleUp) unhandled
          -- A bubble-up signal other than an interrupt, such as a command
          -- addressed to a parent graph: it does not stop the siblings, and is
          -- raised once they have finished.
          signals = [e | e <- unhandled, isBubbleUp e, isNothing (interruptsOf e)]
          -- a task may pause with no interrupt value, as a breakpoint of its subgraph does; the
          -- step pauses all the same
          interrupted = [is | f <- groupFailed group', Just is <- [interruptsOf (failedError f)]]
      case failures <> signals of
        err : _ | tickReraise opts -> throwIO err
        _
          | tickReraise opts && not (null interrupted) -> throwIO (GraphInterrupt (concat interrupted))
          | timedOut -> throwIO (IOError Nothing TimeExpired "" "Timed out" Nothing Nothing)
          | otherwise -> pure group'

-- | The interrupts of a 'GraphInterrupt', raised as is or wrapped in a
-- 'LangGraphError'.
interruptsOf :: SomeException -> Maybe [Interrupt]
interruptsOf e = case fromException e of
  Just (GraphInterrupt is) -> Just is
  _ -> case fromException e of
    Just (GraphError (GraphInterrupt is)) -> Just is
    _ -> Nothing

-- | The channel of the marker recorded for a task that finished with no writes
-- of its own (the Python @NO_WRITES@).
noWritesChannel :: Text
noWritesChannel = "__no_writes__"

-- | The channel of the write that names the node whose failure a node error
-- handler takes over (the Python @ERROR_SOURCE_NODE@).
errorSourceNodeChannel :: Text
errorSourceNodeChannel = "__error_source_node__"

-- | The tag of a task whose completion is not reported to the node-finished
-- callback (the Python @TAG_HIDDEN@).
hiddenTag :: Text
hiddenTag = "langsmith:hidden"

-- | Hand the writes of a finished task to the checkpoint write function, as the
-- Python @PregelRunner.commit@ does:
--
-- * a cancelled task gets an error write appended to its writes, and all its
--   writes are handed over, so the loop can finish the step;
-- * a task that raised an interrupt gets the interrupt and its resume writes;
-- * a task that raised another bubble-up signal gets nothing, the signal being
--   raised by 'tick' once the other tasks have finished;
-- * a task that failed gets an error write appended to its writes, followed,
--   when its node has an error handler, by a write naming the node on
--   'errorSourceNodeChannel', and all its writes are handed over;
-- * a task that succeeded gets its writes, with a no-writes marker appended
--   when it has none or only control writes, and the node-finished callback is
--   called unless the task carries the hidden tag.
--
-- The value of an error write is the text of the failure, since a Haskell
-- exception is not a JSON value.
commit :: PregelRunner -> PregelExecutableTask -> WaitOutcome () -> IO ()
commit runner task outcome = case outcome of
  Cancelled -> appendAndPut [(errorChannel, Aeson.String "cancelled")]
  Failed err -> case interruptsOf err of
    Just interrupts
      | not (null interrupts) -> do
          writes <- readIORef (execTaskWrites task)
          put ((interruptChannel, Aeson.toJSON (map interruptJson interrupts)) : filter ((== resumeChannel) . fst) writes)
      | otherwise -> pure ()
    Nothing
      | isBubbleUp err -> pure ()
      | otherwise ->
          appendAndPut
            ( (errorChannel, Aeson.String (Text.pack (show err)))
                : [(errorSourceNodeChannel, Aeson.String (execTaskName task)) | routesToErrorHandler runner task]
            )
  Completed () -> do
    if hiddenTag `elem` configTags (execTaskConfig task)
      then pure ()
      else mapM_ ($ execTaskName task) (runnerNodeFinished runner)
    writes <- readIORef (execTaskWrites task)
    if all ((`elem` controlChannels) . fst) writes
      then appendAndPut [(noWritesChannel, Aeson.Null)]
      else put writes
  where
    put = runnerPutWrites runner (execTaskId task)
    appendAndPut extra = do
      modifyIORef' (execTaskWrites task) (++ extra)
      readIORef (execTaskWrites task) >>= put
    -- The Python @CONTROL_WRITES@: channels that describe what happened to a
    -- task rather than what it produced.
    controlChannels = [errorChannel, errorSourceNodeChannel, interruptChannel, resumeChannel]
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
            mapM_ (\ctx -> atomically (writeTVar (interruptAnswerSlot ctx) 0)) (execTaskInterruptContext task)
        , retryClearWrites = writeIORef (execTaskWrites task) []
        }
    attempt = do
      result <- execTaskProc task (execTaskInput task) (execTaskConfig task)
      mapM_
        (\update -> mapM_ (\w -> w update (execTaskConfig task)) (execTaskWriters task))
        [v | NodeUpdate v <- nodeResultWrites result]
