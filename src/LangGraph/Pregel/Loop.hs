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
-- | The checkpoint-driven superstep loop of the Pregel engine.
module LangGraph.Pregel.Loop
  ( LoopStatus (..)
  , LoopOptions (..)
  , LoopError (..)
  , PregelLoop
  , withLoop
  , loopStatus
  , loopStep
  , loopStop
  , loopTasks
  , loopCheckpointNs
  , loopOutput
  , loopCheckpoint
  , loopCheckpointConfig
  , loopMetadata
  , loopPendingWrites
  , loopChannels
  , LoopInput (..)
  , FirstOptions (..)
  , isResuming
  , loopFirst
  , loopApply
  , TickEvent (..)
  , TickOptions (..)
  , tick
  , loopRaiseOutOfSteps
  , loopSaveCheckpoint
  , loopSetDurability
  , loopExit
  , loopResuming
  , loopExitWrites
  , loopSetTaskWrites
  , PutWritesOptions (..)
  , loopPutWrites
  , loopFailTask
  , acceptPush
  , matchCachedWrites
  , TaskInterrupts (..)
  , loopTaskInterrupts
  , loopInterrupt
  , loopInterruptAll
  , AfterTickOptions (..)
  , afterTick
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (getCurrentTime)
import LangGraph.Channels.Base (channelAvailable)
import LangGraph.Channels.Checkpoint
  ( ChannelRestoreSpec (..)
  , SomeChannel (..)
  , channelsFromCheckpoint
  , emptyCheckpoint
  )
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , ChannelVersion
  , PendingWrite (..)
  , SaverError
  , writesIdxMap
  )
import LangGraph.Checkpoint.Id (newCheckpointId)
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphDrained, GraphError))
import LangGraph.Pregel.Algo
  ( ApplyResult (..)
  , BreakpointSelector
  , PlanInput (..)
  , PlannedTask (..)
  , PregelTaskWrites (..)
  , TaskKey (..)
  , WritesSource (..)
  , applyWrites
  , prepareNextTasks
  , shouldInterrupt
  , taskIdentifier
  , taskNamespace
  , taskResumeById
  , taskScratchpad
  )
import LangGraph.Pregel.Constants (errorChannel, inputChannel, interruptChannel, nullTaskId, pushChannel, resumeChannel)
import LangGraph.Pregel.Start (RunStart, selectRunStart)
import LangGraph.Interrupt (InterruptContext (..))
import LangGraph.Interrupt qualified as Interrupts
import LangGraph.Pregel.IO
  ( ChannelSelector
  , ChannelValues
  , CommandWrite (..)
  , CommandWriteValue (..)
  , MappedInput (..)
  , mapCommand
  , mapInput
  , mapOutputValues
  )
import LangGraph.Scratchpad (PregelScratchpad (..))
import LangGraph.Types (Command, Durability (..), GraphError (..), Interrupt (..), PathSegment (..), Send (..), Value)

-- | Where the loop stands, following the @status@ of @PregelLoop@ in @_loop.py@.
data LoopStatus
  = -- | The loop has started and the input is not applied yet.
    StatusInput
  | -- | Tasks are planned or running.
    StatusPending
  | -- | The run finished: no task remains.
    StatusDone
  | -- | The run paused before a node.
    StatusInterruptBefore
  | -- | The run paused after a node.
    StatusInterruptAfter
  | -- | The run reached the recursion limit.
    StatusOutOfSteps
  deriving stock (Eq, Show)

-- | The options of a loop: the saver and the configuration that addresses the thread and its
-- checkpoint namespace.
data LoopOptions = LoopOptions
  { -- | The checkpoint saver of the run.
    loopSaver :: CheckpointSaver Value
  , -- | The checkpoint configuration of the run; without an identifier the latest checkpoint loads.
    loopConfig :: CheckpointConfig
  , -- | The recursion limit of the run; a value below @1@ is refused before the run starts.
    loopRecursionLimit :: Int
  }

-- | A failure of the loop: a saver failure, or a channel or input mapping failure.
data LoopError
  = -- | The recursion limit of the run is below @1@.
    LoopInvalidRecursionLimit Int
  | -- | The saver failed.
    LoopSaverFailed SaverError
  | -- | The channels could not be restored, the input could not be mapped, or the writes could not be applied.
    LoopFailed LangGraphError
  | -- | A resume value is @null@, which could not be told apart from a missing answer.
    LoopNullResume
  | -- | A resume without an interrupt identifier while several interrupts wait; the identifiers.
    LoopAmbiguousResume [Text]
  deriving stock (Show)

instance Exception LoopError

-- | The state of one run, as the Python @PregelLoop@ holds it.
data PregelLoop = PregelLoop
  { plSaver :: CheckpointSaver Value
  , plAddressed :: Bool
  , plChannels :: IORef (Map Text (SomeChannel Value))
  , plEncode :: IORef (SomeChannel Value -> Maybe Value)
  , plTriggers :: IORef (Map Text [Text])
  , plRunId :: IORef (Maybe Text)
  , plBaseVersions :: IORef (Map Text ChannelVersion)
  , plStatus :: IORef LoopStatus
  , plStep :: IORef Int
  , plStop :: Int
  , plTasks :: IORef [PlannedTask]
  , plOutput :: IORef (Maybe Value)
  , plCheckpoint :: IORef (Checkpoint Value)
  , plConfig :: IORef CheckpointConfig
  , plMetadata :: IORef CheckpointMetadata
  , plPending :: IORef [PendingWrite Value]
  , plNamespace :: CheckpointNamespace
  , plLimit :: Int
  , plResuming :: IORef Bool
  , plExitWrites :: IORef [PendingWrite Value]
  , plDurability :: IORef Durability
  , plInflight :: IORef (Maybe (MVar (Either SomeException (Either SaverError CheckpointConfig))))
  , plDeferred :: IORef Bool
  }

-- | Start a loop from the checkpoint of the thread and run the action with it. The latest checkpoint
-- loads when the configuration has no checkpoint identifier, the addressed one when it has one, and an
-- empty checkpoint when the thread has none. The step is the stored step plus one and the stop
-- counter is the step plus the recursion limit plus one. A recursion limit below @1@ throws
-- 'LoopInvalidRecursionLimit' before anything loads. A saver failure throws 'LoopSaverFailed'.
withLoop :: LoopOptions -> (PregelLoop -> IO a) -> IO a
withLoop options action = do
  when (loopRecursionLimit options < 1) $
    throwIO (LoopInvalidRecursionLimit (loopRecursionLimit options))
  found <- saverGetTuple (loopSaver options) (loopConfig options)
  tuple <- either (throwIO . LoopSaverFailed) pure found
  (checkpoint, config, metadata, pending) <- case tuple of
    Just t ->
      pure (tupleCheckpoint t, tupleConfig t, tupleMetadata t, fromMaybe [] (tuplePendingWrites t))
    Nothing -> do
      empty <- emptyCheckpoint
      pure (empty, loopConfig options, emptyMetadata, [])
  let step = fromMaybe (-2) (metadataStep metadata) + 1
      ns = fromMaybe (CheckpointNamespace "") (configNamespace (loopConfig options))
  loop <-
    PregelLoop (loopSaver options) (configCheckpoint (loopConfig options) /= Nothing)
      <$> newIORef Map.empty
      <*> newIORef (const Nothing)
      <*> newIORef Map.empty
      <*> newIORef (metadataRunId metadata)
      <*> newIORef (checkpointChannelVersions checkpoint)
      <*> newIORef StatusInput
      <*> newIORef step
      <*> pure (step + loopRecursionLimit options + 1)
      <*> newIORef []
      <*> newIORef Nothing
      <*> newIORef checkpoint
      <*> newIORef config
      <*> newIORef metadata
      <*> newIORef pending
      <*> pure ns
      <*> pure (loopRecursionLimit options)
      <*> newIORef False
      <*> newIORef []
      <*> newIORef DurabilitySync
      <*> newIORef Nothing
      <*> newIORef False
  action loop

-- | The metadata of a thread that has no checkpoint: step @-2@, as @empty_checkpoint@ implies.
emptyMetadata :: CheckpointMetadata
emptyMetadata =
  CheckpointMetadata
    { metadataSource = Nothing
    , metadataStep = Just (-2)
    , metadataParents = Map.empty
    , metadataRunId = Nothing
    , metadataCountersSinceDeltaSnapshot = Map.empty
    , metadataExtra = Map.empty
    }

-- | The status of the loop.
loopStatus :: PregelLoop -> IO LoopStatus
loopStatus = readIORef . plStatus

-- | The current step number of the loop.
loopStep :: PregelLoop -> IO Int
loopStep = readIORef . plStep

-- | The stop counter of the run: the first step plus the recursion limit plus one.
loopStop :: PregelLoop -> Int
loopStop = plStop

-- | The tasks planned for the current step.
loopTasks :: PregelLoop -> IO [PlannedTask]
loopTasks = readIORef . plTasks

-- | The checkpoint namespace of the loop.
loopCheckpointNs :: PregelLoop -> CheckpointNamespace
loopCheckpointNs = plNamespace

-- | The latest output of the run, 'Nothing' before the first output.
loopOutput :: PregelLoop -> IO (Maybe Value)
loopOutput = readIORef . plOutput

-- | The checkpoint the loop holds.
loopCheckpoint :: PregelLoop -> IO (Checkpoint Value)
loopCheckpoint = readIORef . plCheckpoint

-- | The configuration that addresses the checkpoint the loop holds.
loopCheckpointConfig :: PregelLoop -> IO CheckpointConfig
loopCheckpointConfig = readIORef . plConfig

-- | The metadata of the checkpoint the loop holds.
loopMetadata :: PregelLoop -> IO CheckpointMetadata
loopMetadata = readIORef . plMetadata

-- | The pending writes stored with the checkpoint the loop holds.
loopPendingWrites :: PregelLoop -> IO [PendingWrite Value]
loopPendingWrites = readIORef . plPending

-- | The channels of the loop, restored by 'loopFirst' and advanced by 'loopApply'.
loopChannels :: PregelLoop -> IO (Map Text (SomeChannel Value))
loopChannels = readIORef . plChannels

-- | The input of a run.
data LoopInput
  = -- | The run has no input: it resumes the thread.
    NoInput
  | -- | A value mapped to the input channels.
    InputValue Value
  | -- | A @Command@: it always resumes the thread.
    InputCommand Command

-- | What 'loopFirst' needs to start a run.
data FirstOptions = FirstOptions
  { -- | The input of the run.
    firstInput :: LoopInput
  , -- | The run identifier, compared with the one of the stored checkpoint.
    firstRunId :: Maybe Text
  , -- | The channels of the graph, to be restored from the checkpoint.
    firstSpecs :: [SomeChannel Value]
  , -- | The input channels of the graph.
    firstInputChannels :: ChannelSelector
  , -- | The channel-to-nodes trigger map.
    firstTriggerToNodes :: Map Text [Text]
  , -- | The stored form of a channel, as the value the checkpoint holds; 'Nothing' for an empty channel.
    firstEncode :: SomeChannel Value -> Maybe Value
  }

-- | Whether a run resumes, following @_first@: a checkpoint exists and the input is absent, is a
-- @Command@, or the run identifier repeats the one of the stored checkpoint.
isResuming
  :: Bool
  -- ^ Whether a checkpoint exists.
  -> LoopInput
  -> Maybe Text
  -- ^ The run identifier of the run.
  -> Maybe Text
  -- ^ The run identifier stored in the checkpoint metadata.
  -> Bool
isResuming hasCheckpoint input runId stored =
  hasCheckpoint && case input of
    NoInput -> True
    InputCommand _ -> True
    InputValue _ -> runId /= Nothing && runId == stored

-- | Start the run on the loaded checkpoint, following @_first@. The channels are restored from the
-- checkpoint. A resume marks every current channel version as seen by @__interrupt__@. Otherwise the
-- input is mapped to writes, applied as the @__input__@ task, and saved as an input checkpoint. The
-- result is the start the run took; replaying an addressed checkpoint is not handled here.
loopFirst :: PregelLoop -> FirstOptions -> IO RunStart
loopFirst loop options = do
  checkpoint <- readIORef (plCheckpoint loop)
  config <- readIORef (plConfig loop)
  metadata <- readIORef (plMetadata loop)
  restored <- channelsFromCheckpoint (firstSpecs options) checkpoint (Just (plSaver loop)) (Just config)
  chans <- either (throwIO . LoopFailed) pure restored
  writeIORef (plChannels loop) (Map.fromList [(nameOf c, c) | c <- chans])
  writeIORef (plEncode loop) (firstEncode options)
  writeIORef (plTriggers loop) (firstTriggerToNodes options)
  writeIORef (plRunId loop) (firstRunId options)
  let hasCheckpoint = not (Map.null (checkpointChannelVersions checkpoint))
      resuming = isResuming hasCheckpoint (firstInput options) (firstRunId options) (metadataRunId metadata)
  writeIORef (plResuming loop) resuming
  when (hasCheckpoint && plAddressed loop) $ loopFork loop (firstRunId options)
  if resuming
    then do
      held <- readIORef (plCheckpoint loop)
      writeIORef
        (plCheckpoint loop)
        held
          { checkpointVersionsSeen =
              Map.insert interruptChannel (checkpointChannelVersions held) (checkpointVersionsSeen held)
          }
      case firstInput options of
        InputCommand command -> do
          written <- either (throwIO . LoopFailed) pure (mapCommand command)
          -- the resume of a command is stored under the null task, where the tasks read it
          let resumes = [(resumeChannel, v) | w <- written, commandWriteChannel w == resumeChannel, PlainWrite v <- [commandWriteValue w]]
          waiting <- readIORef (plPending loop)
          either throwIO pure (checkResume waiting (map snd resumes))
          loopPutWrites loop (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}) nullTaskId resumes
        _ -> pure ()
    else case firstInput options of
      InputValue value -> do
        mapped <- either (throwIO . LoopFailed) pure (mapInput (firstInputChannels options) value)
        unless (null (mappedWrites mapped)) $ do
          loopApply loop [WritesSource (PregelTaskWrites [] inputChannel (mappedWrites mapped) [])]
          loopSaveCheckpoint loop SourceInput
      _ -> pure ()
  writeIORef (plStatus loop) StatusPending
  pure (selectRunStart hasCheckpoint (plAddressed loop) resuming)
  where
    nameOf (SomeChannel spec) = restoreName spec

-- | Fork the addressed checkpoint before the replayed execution writes anything, following the
-- replay branch of @_first@: the cached @__resume__@ writes of the addressed checkpoint are dropped
-- so an interrupt fires again, and the checkpoint is saved again with source @fork@ and the addressed
-- checkpoint as its parent. The step does not advance, and the other pending writes of the addressed
-- checkpoint (the tasks already finished there) are stored against the fork, so they are not run
-- again. The original branch keeps its checkpoints.
loopFork :: PregelLoop -> Maybe Text -> IO ()
loopFork loop runId = do
  checkpoint <- readIORef (plCheckpoint loop)
  parent <- readIORef (plConfig loop)
  metadata <- readIORef (plMetadata loop)
  pending <- filter ((/= resumeChannel) . pendingChannel) <$> readIORef (plPending loop)
  step <- readIORef (plStep loop)
  newId <- newCheckpointId (Just (step - 1))
  now <- getCurrentTime
  let saved = checkpoint {checkpointId = newId, checkpointTimestamp = now}
      forked = metadata {metadataSource = Just SourceFork, metadataRunId = runId}
  config <- saverPut (plSaver loop) parent saved forked Map.empty >>= either (throwIO . LoopSaverFailed) pure
  forM_ (Set.toList (Set.fromList (map pendingTaskId pending))) $ \taskId ->
    saverPutWrites
      (plSaver loop)
      config
      [(pendingChannel w, pendingValue w) | w <- pending, pendingTaskId w == taskId]
      taskId
      ""
      >>= either (throwIO . LoopSaverFailed) pure
  writeIORef (plCheckpoint loop) saved
  writeIORef (plConfig loop) config
  writeIORef (plMetadata loop) forked
  writeIORef (plPending loop) pending

-- | Apply the writes of tasks to the channels of the loop in one transition, with 'applyWrites'.
-- The checkpoint the loop holds takes the new versions, the versions seen and the updated channels;
-- nothing is saved until 'loopSaveCheckpoint'.
loopApply :: PregelLoop -> [WritesSource] -> IO ()
loopApply loop tasks = do
  checkpoint <- readIORef (plCheckpoint loop)
  channels <- readIORef (plChannels loop)
  triggers <- readIORef (plTriggers loop)
  let versions = checkpointChannelVersions checkpoint
  next <-
    saverNextVersion (plSaver loop) (if Map.null versions then Nothing else Just (maximum (Map.elems versions)))
      >>= either (throwIO . LoopSaverFailed) pure
  result <-
    either (throwIO . LoopFailed) pure $
      applyWrites (const next) channels versions (checkpointVersionsSeen checkpoint) triggers tasks
  writeIORef (plChannels loop) (applyChannels result)
  writeIORef
    (plCheckpoint loop)
    checkpoint
      { checkpointChannelVersions = applyVersions result
      , checkpointVersionsSeen = applyVersionsSeen result
      , checkpointUpdatedChannels = Just (Set.toAscList (applyUpdated result))
      }

-- | Whether the loop is resuming a thread: set by 'loopFirst', cleared by 'afterTick'.
loopResuming :: PregelLoop -> IO Bool
loopResuming = readIORef . plResuming

-- | The delay writes 'afterTick' moved aside under durability @exit@, kept in memory until the
-- run exits.
loopExitWrites :: PregelLoop -> IO [PendingWrite Value]
loopExitWrites = readIORef . plExitWrites

-- | Set the writes of the planned task with the given identifier, as the runner does when the task
-- finishes. A task that is not planned is left alone.
loopSetTaskWrites :: PregelLoop -> Text -> [(Text, Value)] -> IO ()
loopSetTaskWrites loop taskId writes =
  modifyIORef' (plTasks loop) (map set)
  where
    set t
      | plannedId t == taskId = t {plannedWrites = (plannedWrites t) {twWrites = writes}}
      | otherwise = t

-- | What 'afterTick' needs from the graph.
data AfterTickOptions = AfterTickOptions
  { -- | The output channels of the graph.
    afterOutput :: ChannelSelector
  , -- | The sink of the @values@ chunk; it is called only when an output channel changed.
    afterEmitValues :: ChannelValues -> IO ()
  , -- | The after-breakpoint of the graph, if any.
    afterInterruptAfter :: Maybe BreakpointSelector
  , -- | The durability mode of the run.
    afterDurability :: Durability
  }

-- | Finish the step, following @after_tick@ of @_loop.py@: apply the writes of the tasks of the
-- step, emit the @values@ chunk, move the pending writes to the exit accumulator under durability
-- @exit@, clear the pending writes, save a @loop@ checkpoint, check the after-breakpoint (it
-- pauses the run with an empty 'GraphInterrupt' and status 'StatusInterruptAfter'), and clear the
-- resuming flag. The step counter advances only inside the save, so a failed save leaves it.
afterTick :: PregelLoop -> AfterTickOptions -> IO ()
afterTick loop options = do
  tasks <- readIORef (plTasks loop)
  loopApply loop [WritesSource (plannedWrites t) | t <- tasks]
  encode <- readIORef (plEncode loop)
  channels <- readIORef (plChannels loop)
  let reader name = maybe (Left EmptyChannel) Right (Map.lookup name channels >>= encode)
      writes = concatMap (twWrites . plannedWrites) tasks
  chunk <- either (throwIO . LoopFailed) pure (mapOutputValues reader (afterOutput options) (Just writes))
  mapM_ (afterEmitValues options) chunk
  pending <- readIORef (plPending loop)
  loopSetDurability loop (afterDurability options)
  when (afterDurability options == DurabilityExit) $
    modifyIORef' (plExitWrites loop) (<> pending)
  writeIORef (plPending loop) []
  loopSaveCheckpoint loop SourceLoop
  checkpoint <- readIORef (plCheckpoint loop)
  let seen = Map.findWithDefault Map.empty interruptChannel (checkpointVersionsSeen checkpoint)
      breaks = case afterInterruptAfter options of
        Nothing -> []
        Just selector ->
          shouldInterrupt (checkpointChannelVersions checkpoint) seen selector (twName . plannedWrites) (const []) tasks
  unless (null breaks) $ do
    writeIORef (plStatus loop) StatusInterruptAfter
    writeIORef (plResuming loop) False
    throwIO (GraphError (GraphInterrupt []))
  writeIORef (plResuming loop) False

-- | What 'loopPutWrites' needs from the graph.
data PutWritesOptions = PutWritesOptions
  { -- | Give a write its final form, as a message write gets its final identifier: it is called
    -- with the channel and the value of every write that is kept.
    putFinalize :: Text -> Value -> Value
  , -- | The sink of the task output chunk; it is called once per call with the task and its writes.
    putEmitOutput :: Text -> [(Text, Value)] -> IO ()
  }

-- | Record the writes of a task, following @put_writes@ of @_loop.py@. A call without writes does
-- nothing. When every write goes to a special channel (see 'writesIdxMap') the last write to each
-- channel wins. A write to a channel the loop does not track and that is not a special channel is
-- skipped. The writes get their final form from 'putFinalize'. The entries of the task replace its
-- earlier ones, except that the null task only replaces its entries on special channels. Unless the
-- durability is @exit@, the writes are submitted to the saver against the checkpoint the loop holds.
-- The task output chunk is emitted once with 'putEmitOutput'.
loopPutWrites :: PregelLoop -> PutWritesOptions -> Text -> [(Text, Value)] -> IO ()
loopPutWrites loop options taskId writes0 =
  unless (null writes0) $ do
    channels <- readIORef (plChannels loop)
    let special c = Map.member c writesIdxMap
        deduped
          | all (special . fst) writes0 = lastWins writes0
          | otherwise = writes0
        tracked (c, _) = special c || Map.member c channels
        writes = [(c, putFinalize options c v) | (c, v) <- filter tracked deduped]
        stale w
          | taskId == nullTaskId = pendingTaskId w == taskId && special (pendingChannel w)
          | otherwise = pendingTaskId w == taskId
    modifyIORef' (plPending loop) $ \pending ->
      filter (not . stale) pending <> [PendingWrite taskId c v | (c, v) <- writes]
    mode <- readIORef (plDurability loop)
    unless (mode == DurabilityExit || null writes) $ do
      config <- readIORef (plConfig loop)
      checkpoint <- readIORef (plCheckpoint loop)
      let target = config {configCheckpoint = Just (checkpointId checkpoint)}
      saverPutWrites (plSaver loop) target writes taskId "" >>= either (throwIO . LoopSaverFailed) pure
    putEmitOutput options taskId writes
  where
    -- keep the last write of each channel, at the position of that last write
    lastWins ws = reverse (go Set.empty (reverse ws))
      where
        go _ [] = []
        go seen (w : rest)
          | fst w `Set.member` seen = go seen rest
          | otherwise = w : go (Set.insert (fst w) seen) rest

-- | Record the failure of a task, following the error write of @put_writes@ in @_loop.py@: the error
-- is stored as an @__error__@ write of the task, next to the committed writes of the tasks that
-- succeeded. Nothing else changes: no loop checkpoint is saved, the step does not advance and the
-- channels are not touched, so the next run of the thread hands the stored writes back to the
-- finished tasks and runs only the unfinished ones.
loopFailTask :: PregelLoop -> Text -> Value -> IO ()
loopFailTask loop taskId err =
  loopPutWrites loop (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}) taskId [(errorChannel, err)]

-- | Accept a push task produced by a running task, following @accept_push@ of @_loop.py@. The task
-- joins the tasks of the current step (the step does not change), its identifier is computed from
-- the checkpoint, the step, the node and the index of the write, and the identifier of the producing
-- task, so the same push planned again gets the same identifier. The task event is emitted, and the
-- pending writes stored under its identifier are handed back to it. It is 'Nothing' when the node is
-- not one of the given nodes.
acceptPush
  :: PregelLoop
  -> [Text]
  -- ^ The node names of the graph.
  -> (TickEvent -> IO ())
  -- ^ The sink of the task event.
  -> PlannedTask
  -- ^ The task that produced the push.
  -> Int
  -- ^ The index of the write that produced it.
  -> Send Value
  -> IO (Maybe PlannedTask)
acceptPush loop nodes emit parent idx send
  | sendNode send `notElem` nodes = pure Nothing
  | otherwise = do
      checkpoint <- readIORef (plCheckpoint loop)
      step <- readIORef (plStep loop)
      pending <- readIORef (plPending loop)
      let parentNs = unCheckpointNamespace (plNamespace loop)
          name = sendNode send
          tid =
            taskIdentifier
              (unCheckpointId (checkpointId checkpoint) <> ":" <> plannedId parent)
              parentNs
              step
              name
              (PushKey idx)
          path = [PathText pushChannel, PathTuple (twPath (plannedWrites parent)), PathInt idx, PathText (plannedId parent)]
          task =
            PlannedTask
              { plannedId = tid
              , plannedNamespace = taskNamespace parentNs name tid
              , plannedWrites = PregelTaskWrites path name (storedWrites pending tid) [pushChannel]
              , plannedSend = Just send
              }
      modifyIORef' (plTasks loop) (\ts -> filter ((/= tid) . plannedId) ts <> [task])
      emit (EventTask task)
      pure (Just task)

-- | The stored writes of a task, without the error, interrupt and resume writes.
storedWrites :: [PendingWrite Value] -> Text -> [(Text, Value)]
storedWrites pending tid =
  [ (pendingChannel w, pendingValue w)
  | w <- pending
  , pendingTaskId w == tid
  , pendingChannel w `notElem` [errorChannel, interruptChannel, resumeChannel]
  ]

-- | Give the tasks of the step that have no writes the writes the checkpoint stores for them,
-- following @_match_writes@ of @_loop.py@, and report each restored task once with
-- 'EventCachedWrites'. A task that already has writes is left alone, so a second call restores and
-- emits nothing. The result is the tasks restored by this call.
matchCachedWrites :: PregelLoop -> (TickEvent -> IO ()) -> IO [PlannedTask]
matchCachedWrites loop emit = do
  pending <- readIORef (plPending loop)
  tasks <- readIORef (plTasks loop)
  let restore t
        | null (twWrites (plannedWrites t)) =
            case storedWrites pending (plannedId t) of
              [] -> (t, Nothing)
              ws -> let t' = t {plannedWrites = (plannedWrites t) {twWrites = ws}} in (t', Just t')
        | otherwise = (t, Nothing)
      results = map restore tasks
      matched = [t | (_, Just t) <- results]
  writeIORef (plTasks loop) (map fst results)
  mapM_ (emit . EventCachedWrites) matched
  pure matched

-- | An event 'tick' emits to the caller while it plans a step.
data TickEvent
  = -- | The checkpoint the step is planned against: its configuration, metadata and value.
    EventCheckpoint CheckpointConfig CheckpointMetadata (Checkpoint Value)
  | -- | A task of the step, before it runs.
    EventTask PlannedTask
  | -- | A task whose writes came back from the pending writes of the checkpoint or from the cache.
    EventCachedWrites PlannedTask

-- | What 'tick' needs from the graph.
data TickOptions = TickOptions
  { -- | The nodes of the graph with their trigger channels, in order.
    tickNodes :: [(Text, [Text])]
  , -- | The pending @Send@ packets, read from the channels of the loop.
    tickSends :: Map Text (SomeChannel Value) -> [Send Value]
  , -- | The before-breakpoint of the graph, if any.
    tickInterruptBefore :: Maybe BreakpointSelector
  , -- | The reason the run is drained, if it is.
    tickDrain :: IO (Maybe Text)
  , -- | The sink of the debug events.
    tickEmit :: TickEvent -> IO ()
  }

-- | Plan the next step, following @tick@ of @_loop.py@. A step past the stop counter sets the status
-- to 'StatusOutOfSteps' and returns 'False'; use 'loopRaiseOutOfSteps' to raise the recursion error.
-- An empty plan sets 'StatusDone' and returns 'False'. Otherwise the checkpoint and task events are
-- emitted, the pending writes of the checkpoint are handed back to the tasks with the same
-- identifier (the error, interrupt and resume writes are not), a before-breakpoint pauses the run
-- with an empty 'GraphInterrupt' and status 'StatusInterruptBefore', a drain throws 'GraphDrained',
-- the cached writes are emitted, and the result is 'True': the step should run.
tick :: PregelLoop -> TickOptions -> IO Bool
tick loop options = do
  step <- readIORef (plStep loop)
  if step > plStop loop
    then writeIORef (plStatus loop) StatusOutOfSteps >> pure False
    else do
      checkpoint <- readIORef (plCheckpoint loop)
      channels <- readIORef (plChannels loop)
      config <- readIORef (plConfig loop)
      metadata <- readIORef (plMetadata loop)
      pending <- readIORef (plPending loop)
      triggers <- readIORef (plTriggers loop)
      let plan =
            PlanInput
              { planCheckpointId = unCheckpointId (checkpointId checkpoint)
              , planParentNs = unCheckpointNamespace (plNamespace loop)
              , planStep = step
              , planNodes = tickNodes options
              , planVersions = checkpointChannelVersions checkpoint
              , planVersionsSeen = checkpointVersionsSeen checkpoint
              , planAvailable = maybe False availableOf . (`Map.lookup` channels)
              , planSends = tickSends options channels
              , planUpdated = checkpointUpdatedChannels checkpoint
              , planTriggerToNodes = triggers
              }
          handBack t =
            let writes =
                  [ (pendingChannel w, pendingValue w)
                  | w <- pending
                  , pendingTaskId w == plannedId t
                  , pendingChannel w `notElem` [errorChannel, interruptChannel, resumeChannel]
                  ]
             in t {plannedWrites = (plannedWrites t) {twWrites = writes}}
          tasks' = map handBack (prepareNextTasks plan)
      writeIORef (plTasks loop) tasks'
      if null tasks'
        then writeIORef (plStatus loop) StatusDone >> pure False
        else do
          tickEmit options (EventCheckpoint config metadata checkpoint)
          mapM_ (tickEmit options . EventTask) tasks'
          let seen = Map.findWithDefault Map.empty interruptChannel (checkpointVersionsSeen checkpoint)
              breaks = case tickInterruptBefore options of
                Nothing -> []
                Just selector ->
                  shouldInterrupt (checkpointChannelVersions checkpoint) seen selector (twName . plannedWrites) (const []) tasks'
          unless (null breaks) $ do
            writeIORef (plStatus loop) StatusInterruptBefore
            throwIO (GraphError (GraphInterrupt []))
          drained <- tickDrain options
          mapM_ (throwIO . GraphDrained) drained
          mapM_ (tickEmit options . EventCachedWrites) (filter (not . null . twWrites . plannedWrites) tasks')
          pure True
  where
    availableOf (SomeChannel sp) = channelAvailable (restoreChannel sp)

-- | Raise the recursion error of a run whose status is 'StatusOutOfSteps': the limit is the stop
-- counter minus the first step minus one. It does nothing in any other status. The caller raises it
-- after the last saved checkpoint has been streamed.
loopRaiseOutOfSteps :: PregelLoop -> IO ()
loopRaiseOutOfSteps loop = do
  status <- readIORef (plStatus loop)
  when (status == StatusOutOfSteps) $
    throwIO (GraphError (GraphRecursionError (plLimit loop)))

-- | Save the checkpoint the loop holds as a new checkpoint of the given source, then advance the
-- step, clear the pending writes and move the loop to the saved checkpoint. The channel values are
-- the stored forms given by 'firstEncode'.
loopSaveCheckpoint :: PregelLoop -> CheckpointSource -> IO ()
loopSaveCheckpoint loop source = do
  awaitSave loop
  checkpoint <- readIORef (plCheckpoint loop)
  channels <- readIORef (plChannels loop)
  encode <- readIORef (plEncode loop)
  step <- readIORef (plStep loop)
  parent <- readIORef (plConfig loop)
  base <- readIORef (plBaseVersions loop)
  runId <- readIORef (plRunId loop)
  newId <- newCheckpointId (Just step)
  now <- getCurrentTime
  let saved =
        checkpoint
          { checkpointId = newId
          , checkpointTimestamp = now
          , checkpointValues = Map.mapMaybe encode channels
          }
      versions = checkpointChannelVersions saved
      fresh = Map.filterWithKey (\k v -> Map.lookup k base /= Just v) versions
      metadata =
        CheckpointMetadata
          { metadataSource = Just source
          , metadataStep = Just step
          , metadataParents = Map.empty
          , metadataRunId = runId
          , metadataCountersSinceDeltaSnapshot = Map.empty
          , metadataExtra = Map.empty
          }
  mode <- readIORef (plDurability loop)
  let commit config newBase = do
        writeIORef (plCheckpoint loop) saved
        writeIORef (plConfig loop) config
        writeIORef (plMetadata loop) metadata
        writeIORef (plPending loop) []
        writeIORef (plBaseVersions loop) newBase
        writeIORef (plStep loop) (step + 1)
  case mode of
    DurabilitySync -> do
      config <- saverPut (plSaver loop) parent saved metadata fresh >>= either (throwIO . LoopSaverFailed) pure
      commit config versions
    DurabilityAsync -> do
      -- the save runs beside the next step; the next save and the exit wait for it
      done <- newEmptyMVar
      _ <- forkIO (try (saverPut (plSaver loop) parent saved metadata fresh) >>= putMVar done)
      writeIORef (plInflight loop) (Just done)
      commit parent {configCheckpoint = Just newId} versions
    DurabilityExit -> do
      -- nothing is saved until 'loopExit'; the base versions stay so the exit save carries them all
      writeIORef (plDeferred loop) True
      commit parent base

-- | Set the durability mode of the loop: @sync@ waits for each save, @async@ lets the save run beside
-- the next step, and @exit@ saves only at 'loopExit'. The default is @sync@; 'afterTick' sets it from
-- its options.
loopSetDurability :: PregelLoop -> Durability -> IO ()
loopSetDurability loop = writeIORef (plDurability loop)

-- | Wait for the save an @async@ step left running and rethrow its failure.
awaitSave :: PregelLoop -> IO ()
awaitSave loop = do
  inflight <- readIORef (plInflight loop)
  writeIORef (plInflight loop) Nothing
  forM_ inflight $ \done -> do
    result <- takeMVar done
    case result of
      Left e -> throwIO (e :: SomeException)
      Right (Left failure) -> throwIO (LoopSaverFailed failure)
      Right (Right _) -> pure ()

-- | Finish the run: wait for a running @async@ save, and under durability @exit@ save the checkpoint
-- the loop holds, once, with the parent the run started from. It does nothing when nothing is waiting.
loopExit :: PregelLoop -> IO ()
loopExit loop = do
  awaitSave loop
  deferred <- readIORef (plDeferred loop)
  when deferred $ do
    writeIORef (plDeferred loop) False
    checkpoint <- readIORef (plCheckpoint loop)
    parent <- readIORef (plConfig loop)
    metadata <- readIORef (plMetadata loop)
    base <- readIORef (plBaseVersions loop)
    let versions = checkpointChannelVersions checkpoint
        fresh = Map.filterWithKey (\k v -> Map.lookup k base /= Just v) versions
    config <- saverPut (plSaver loop) parent checkpoint metadata fresh >>= either (throwIO . LoopSaverFailed) pure
    writeIORef (plConfig loop) config
    writeIORef (plBaseVersions loop) versions

-- | What a task needs to ask questions: its scratchpad, whose resume slot holds the answers the
-- stored writes carry, the context its node calls the interrupt action with, and the answers the
-- node has consumed in this attempt.
data TaskInterrupts = TaskInterrupts
  { -- | The scratchpad of the task, with the resume values of its stored writes.
    tiScratchpad :: PregelScratchpad
  , -- | The context the node calls the interrupt action with.
    tiContext :: InterruptContext
  , -- | The answers the node has consumed so far, as the interrupt action recorded them.
    tiRecorded :: IORef [Value]
  }

-- | Build the interrupt state of a planned task, following @_scratchpad@: the answers come from
-- the @__resume__@ writes of the task, by slot, and from the resume of the null task, which answers
-- the next question; a map resume is looked up by interrupt identifier.
loopTaskInterrupts :: PregelLoop -> PlannedTask -> IO TaskInterrupts
loopTaskInterrupts loop task = do
  pending <- readIORef (plPending loop)
  step <- readIORef (plStep loop)
  pad <- taskScratchpad pending (plannedId task) step (plStop loop)
  answers <- newTVarIO (scratchpadResume pad)
  slot <- newTVarIO 0
  recorded <- newIORef []
  let -- the slot answers come first: an identifier only answers a slot no answer covers
      covered = [Interrupts.interruptId (plannedNamespace task) i | i <- [0 .. length (scratchpadResume pad) - 1]]
      byId = foldr Map.delete (taskResumeById pending) covered
      context =
        InterruptContext
          { interruptNamespace = plannedNamespace task
          , interruptAnswers = answers
          , interruptResumeById = byId
          , interruptAnswerSlot = slot
          , interruptRecordAnswer = writeIORef recorded
          }
  pure (TaskInterrupts pad context recorded)

-- | Record the interrupt of a node on its task and pause the run, following @output_writes@ and
-- the commit of the runner: the interrupts are persisted as an @__interrupt__@ write of the task,
-- next to the answers already consumed in the @__resume__@ slot, and the run pauses with the graph
-- interrupt carrying the interrupt values. The saved checkpoint, the step and the channels do not
-- change, so the next run of the thread asks the next question.
loopInterrupt :: PregelLoop -> PlannedTask -> TaskInterrupts -> [Interrupt] -> IO a
loopInterrupt loop task interrupts raised = loopInterruptAll loop [(task, interrupts, raised)]

-- | Collect every interrupt of a step into the one graph interrupt of the run, following the
-- commit of the runner: each task persists its own @__interrupt__@ write (and its answers), and
-- the run pauses once, with the interrupts of all the tasks in order.
loopInterruptAll :: PregelLoop -> [(PlannedTask, TaskInterrupts, [Interrupt])] -> IO a
loopInterruptAll loop entries = do
  forM_ entries $ \(task, interrupts, raised) -> persistInterrupt loop task interrupts raised
  throwIO (GraphError (GraphInterrupt (concat [raised | (_, _, raised) <- entries])))

-- | The interrupt identifiers still waiting for an answer: the last @__interrupt__@ write of
-- each task, which the later attempt of the task replaces.
waitingInterruptIds :: [PendingWrite Value] -> [Maybe Text]
waitingInterruptIds pending =
  concatMap entries (Map.elems lastWrites)
  where
    lastWrites = Map.fromList [(pendingTaskId w, pendingValue w) | w <- pending, pendingChannel w == interruptChannel, pendingTaskId w /= nullTaskId]
    entries (Aeson.Array xs) = map entryId (toList xs)
    entries _ = []
    entryId (Aeson.Object o) = case KeyMap.lookup "id" o of
      Just (Aeson.String t) -> Just t
      _ -> Nothing
    entryId _ = Nothing

-- | Refuse a resume that cannot be applied: a @null@ answer, or a bare answer while several
-- interrupts wait, which would not say which one it answers.
checkResume :: [PendingWrite Value] -> [Value] -> Either LoopError ()
checkResume pending resumes = do
  when (any hasNull resumes) (Left LoopNullResume)
  let waiting = waitingInterruptIds pending
  when (length waiting > 1 && any bare resumes) (Left (LoopAmbiguousResume [i | Just i <- waiting]))
  where
    hasNull Aeson.Null = True
    hasNull (Aeson.Object o) = any (== Aeson.Null) (KeyMap.elems o)
    hasNull _ = False
    bare (Aeson.Object _) = False
    bare _ = True

-- | Persist the @__interrupt__@ write of a task, next to the answers it already consumed.
persistInterrupt :: PregelLoop -> PlannedTask -> TaskInterrupts -> [Interrupt] -> IO ()
persistInterrupt loop task interrupts raised = do
  answers <- readIORef (tiRecorded interrupts)
  let interruptWrite =
        ( interruptChannel
        , Aeson.toJSON [Aeson.object ["value" Aeson..= interruptValue i, "id" Aeson..= interruptId i] | i <- raised]
        )
      resumeWrite = [(resumeChannel, Aeson.toJSON answers) | not (null answers)]
  loopPutWrites
    loop
    (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()})
    (plannedId task)
    (interruptWrite : resumeWrite)
