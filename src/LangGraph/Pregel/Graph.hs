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
{-# LANGUAGE PatternSynonyms #-}

-- | The compiled graph and its public operations: invoke, stream, state, history and update.
module LangGraph.Pregel.Graph
  ( RunStart (..)
  , selectRunStart
  , NodeContext (..)
  , GraphNode (..)
  , pattern GraphNode
  , StreamLink (..)
  , subgraphNamespace
  , runSubgraph
  , Pregel (..)
  , InvokeOptions (..)
  , defaultInvokeOptions
  , InvokeResult (..)
  , invoke
  , StreamOptions (..)
  , StreamResult (..)
  , stream
  , streamTo
  , SubgraphStreamResult (..)
  , streamSubgraphs
  , StateOptions (..)
  , defaultStateOptions
  , getState
  , getStateWith
  , prepareStateSnapshot
  , prepareStateSnapshotWith
  , HistoryOptions (..)
  , defaultHistoryOptions
  , getStateHistory
  , defaultWriters
  , StateUpdateRequest (..)
  , updateState
  , bulkUpdateState
  ) where

import Control.Exception (ErrorCall (..), SomeException, fromException, throwIO, toException, try)
import Control.Monad (unless, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (for_, toList)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, nub, sort)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Data.Traversable (for)
import LangGraph.Cache.Base (Cache, Namespace (..))
import LangGraph.Cache.Key (cacheLookup, cacheStore)
import LangGraph.Checkpoint.Id (newCheckpointId)
import LangGraph.Channels.Base (channelAvailable)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..), channelsFromCheckpoint)
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointSource (..)
  , CheckpointConfig (configCheckpoint, configNamespace, configThreadId)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , MetadataValue
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , PendingWrite (..)
  , ThreadId (..)
  )
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError))
import LangGraph.Interrupt (InterruptContext)
import LangGraph.Pregel.Algo
  ( ApplyResult (..)
  , BreakpointSelector
  , PlanInput (..)
  , PlannedTask (..)
  , PregelTaskWrites (..)
  , WritesSource (..)
  , applyWrites
  , interruptIdsOf
  , prepareNextTasks
  )
import LangGraph.Pregel.Constants (errorChannel, hiddenTag, interruptChannel, namespaceEnd, namespaceSeparator, resumeChannel, returnChannel)
import LangGraph.Pregel.Debug
  ( debugEvent
  , mapDebugCheckpoint
  , mapDebugTaskResults
  , mapDebugTasks
  , plannedExecutable
  )
import LangGraph.Pregel.IO
  ( ChannelSelector (..)
  , ChannelValues (..)
  , OutputTask (..)
  , mapOutputUpdates
  , readChannels
  )
import LangGraph.Pregel.Loop
  ( AfterTickOptions (..)
  , FirstOptions (..)
  , LoopInput (..)
  , LoopError (..)
  , LoopOptions (..)
  , LoopStatus (..)
  , PregelLoop
  , PutWritesOptions (..)
  , TaskInterrupts (..)
  , TickEvent (..)
  , TickOptions (..)
  , afterTick
  , loopChannels
  , loopCheckpoint
  , loopCheckpointConfig
  , loopMetadata
  , loopPendingWrites
  , loopStatus
  , loopStep
  , loopExit
  , loopFirst
  , loopPutWrites
  , loopRaiseOutOfSteps
  , loopResuming
  , loopSetAddressed
  , loopSetDurability
  , loopSetTags
  , loopSetTaskWrites
  , loopTaskInterrupts
  , loopTasks
  , savedSends
  , tick
  , withLoopLoaded
  )
import LangGraph.Pregel.Executor (withBackgroundExecutor)
import LangGraph.Pregel.Node (NodeResult (NodeUpdate))
import LangGraph.Pregel.Replay (ReplayState, newReplayState, replayCheckpoint)
import LangGraph.Pregel.Runner (PregelExecutableTask (..), newPregelRunner)
import LangGraph.Pregel.Runner qualified as Runner
import LangGraph.Pregel.Start (RunStart (..), selectRunStart)
import LangGraph.Types
  ( CachePolicy (..)
  , ConfigValue (..)
  , Command (..)
  , Durability (..)
  , GraphError (..)
  , Goto (..)
  , Interrupt (..)
  , PregelTask (..)
  , RetryPolicy
  , ResumeValue (..)
  , RunConfig (configConfigurable, configTags)
  , Send (..)
  , StateSnapshot (..)
  , StreamMode (..)
  , TaskState (..)
  , Value
  )
import LangGraph.Types.Config (defaultRunConfig)

-- | What a node body sees while it runs: the channels as the step started and the context through
-- which it asks questions with the interrupt action.
data NodeContext = NodeContext
  { -- | Read a channel by name; 'Nothing' when it is empty.
    nodeRead :: Text -> Maybe Value
  , -- | The context to call the interrupt action with.
    nodeInterrupt :: InterruptContext
  , -- | The saver of the running graph, which a subgraph inherits.
    nodeSaver :: CheckpointSaver Value
  , -- | The configuration of the next subgraph call of this task: the thread of the run at the
    -- checkpoint namespace of the task. Each call returns a distinct namespace, see 'subgraphNamespace'.
    nodeSubgraphConfig :: IO CheckpointConfig
  , -- | Where a subgraph run by this task sends its chunks: the namespace of the child, which is
    -- the namespace of the parent followed by the node name, and the sink of the whole run.
    nodeStream :: StreamLink
  , -- | The argument of the @Send@ that made this task, 'Nothing' for a task a channel triggered.
    nodeSend :: Maybe Value
  , -- | The options of the running graph. A subgraph run by this task inherits its recursion
    -- limit, durability and cache.
    nodeRun :: InvokeOptions
  , -- | The replay state of the run when it replays a checkpoint, which a subgraph reads to load
    -- the checkpoint it had before the replayed point.
    nodeReplay :: Maybe ReplayState
  , -- | Whether the run resumes: the task runs again after a pause or a failure of its step, so a
    -- subgraph it runs continues from its own checkpoint, see 'runSubgraph'. This is the
    -- @CONFIG_KEY_RESUMING@ of the parent.
    nodeResuming :: Bool
  , -- | The answers of the caller by interrupt identifier that the task itself does not use. A
    -- subgraph this task runs, paused on a question, is resumed with the ones that are its own.
    nodeResumeById :: Map Text Value
  , -- | Take the plain answer of the caller for a subgraph this task runs. The answer is given
    -- once: the question of the subgraph that takes it is the only one it answers.
    nodeTakeNull :: IO (Maybe Value)
  }

-- | The link between a running graph and the stream it feeds: the namespace its chunks carry, the
-- modes it emits and the sink that receives every chunk with its namespace. The parent has the empty
-- namespace and a child the path of node names that leads to it.
data StreamLink = StreamLink
  { -- | The namespace of the graph that holds this link.
    linkNamespace :: [Text]
  , -- | The modes whose chunks are emitted.
    linkModes :: [StreamMode]
  , -- | The sink of the stream, called with the namespace, the mode and the chunk, in event order.
    linkEmit :: [Text] -> StreamMode -> Value -> IO ()
  }

-- | The checkpoint namespace of the n-th call (from @0@) of a subgraph by one task, given the
-- namespace of the task, which is the parent namespace, the node name and the task identifier joined
-- by @|@ and @:@. The first call uses the namespace of the task; each later call adds a level named
-- by the node and the call index.
subgraphNamespace :: Text -> Text -> Int -> Text
subgraphNamespace taskNs name n
  | n <= 0 = taskNs
  | otherwise = taskNs <> namespaceSeparator <> name <> namespaceEnd <> Text.pack (show n)

-- | Run a compiled graph as a nested loop from a node body. The nested graph shares the saver of
-- the running graph and runs under the checkpoint namespace of the calling task, so its checkpoints
-- are kept apart from those of the parent. An interrupt it raises is raised again in the calling
-- node, so it pauses the parent: a question as well as a breakpoint of the child, because only the
-- root run suppresses the pause (@_suppress_interrupt@ of @_loop.py@).
--
-- When the run of the parent resumes and the child has a checkpoint, the child continues from it
-- and the input is not applied again, whatever the cause of the pause, as the child of Python does
-- through @CONFIG_KEY_RESUMING@. A child paused on a question is given the answer of the caller: the
-- answers by interrupt identifier that are its own, otherwise the plain answer, which the parent
-- gives once.
--
-- The child decides from the checkpoint it loads: on a replay, the one it had before the replayed
-- point (an empty start when a first visit finds none), otherwise its latest. A pause is always
-- thrown, so 'invokeInterrupts' of the result is always empty.
runSubgraph :: Pregel -> NodeContext -> LoopInput -> IO InvokeResult
runSubgraph sub context input0 = do
  config <- nodeSubgraphConfig context
  -- the checkpoint the child decides from is the one it loads: on a replay, the one it had before
  -- the replayed point (none on a first visit that finds nothing), otherwise its latest
  found <- case nodeReplay context of
    Just replay -> replayCheckpoint replay (nodeSaver context) config
    Nothing -> saverGetTuple (nodeSaver context) config
  chosen <- either (throwIO . LoopSaverFailed) pure found
  let stored = fmap (fromMaybe [] . tuplePendingWrites) chosen
      waiting = maybe False (any ((== interruptChannel) . pendingChannel)) stored
      ownIds = maybe Set.empty interruptIdsOf stored
      ownAnswers = Map.filterWithKey (\i _ -> i `Set.member` ownIds) (nodeResumeById context)
  input <-
    if nodeResuming context && isJust stored
      then
        if not waiting
          then pure NoInput
          else
            if not (Map.null ownAnswers)
              then pure (resumeWith (ResumeById ownAnswers))
              else maybe NoInput (resumeWith . ResumeOne) <$> nodeTakeNull context
      else pure input0
  let childOptions =
        (nodeRun context)
          { invokeConfig = config
          , invokeMode = StreamValues
          , invokeRunId = Nothing
          , invokeReplay = nodeReplay context
          , invokeNested = True
          , invokeChosen = Just chosen
          }
  (output, _, _) <-
    runGraphIn (nodeStream context) sub {pregelSaver = nodeSaver context} childOptions input
  pure InvokeResult {invokeValue = output, invokeInterrupts = []}
  where
    resumeWith answer = InputCommand (Command Nothing Nothing (Just answer) (GotoNodes []))

-- | A node of the graph: its name, the channels it subscribes to, its body, which returns the
-- writes of the task as pairs of channel and value, its tags, its retry policies and its cache
-- policy. The 'GraphNode' pattern builds a node with no tag, no retry policy and no cache policy.
data GraphNode = MkGraphNode
  { -- | The name of the node.
    graphNodeName :: Text
  , -- | The channels whose new versions trigger the node.
    graphNodeTriggers :: [Text]
  , -- | The body of the node.
    graphNodeBody :: NodeContext -> IO [(Text, Value)]
  , -- | The tags of the node. A task of a node that carries the hidden tag is left out of the
    -- @*@ breakpoints, of the @updates@ chunks and of the @task@ debug events.
    graphNodeTags :: [Text]
  , -- | The retry policies of the node, tried in order when its body fails; none means one attempt.
    graphNodeRetryPolicies :: [RetryPolicy]
  , -- | The cache policy of the node. It takes effect when the run options hold a cache.
    graphNodeCachePolicy :: Maybe CachePolicy
  }

-- | A node from its name, its trigger channels and its body, with no tag, no retry policy and no
-- cache policy.
pattern GraphNode :: Text -> [Text] -> (NodeContext -> IO [(Text, Value)]) -> GraphNode
pattern GraphNode name triggers body <- MkGraphNode name triggers body _ _ _
  where
    GraphNode name triggers body = MkGraphNode name triggers body [] [] Nothing

{-# COMPLETE GraphNode #-}

-- | A compiled graph: its nodes, channels, input and output channels, saver and breakpoints.
data Pregel = Pregel
  { -- | The nodes of the graph, in order.
    pregelNodes :: [GraphNode]
  , -- | The channels of the graph.
    pregelChannels :: [SomeChannel Value]
  , -- | The input channels of the graph.
    pregelInput :: ChannelSelector
  , -- | The output channels of the graph.
    pregelOutput :: ChannelSelector
  , -- | The checkpoint saver of the graph.
    pregelSaver :: CheckpointSaver Value
  , -- | The stored form of a channel; 'Nothing' for an empty channel.
    pregelEncode :: SomeChannel Value -> Maybe Value
  , -- | The before-breakpoint of the graph, if any.
    pregelInterruptBefore :: Maybe BreakpointSelector
  , -- | The after-breakpoint of the graph, if any.
    pregelInterruptAfter :: Maybe BreakpointSelector
  , -- | The writers of the nodes: from a node name and the values an update gives, the writes the
    -- node would make, such as the writes that trigger its successors. 'defaultWriters' keeps the
    -- values as they are.
    pregelWriters :: Text -> [(Text, Value)] -> [(Text, Value)]
  }

-- | The writers that add nothing to the values of an update.
defaultWriters :: Text -> [(Text, Value)] -> [(Text, Value)]
defaultWriters _ = id

-- | The options of one invocation.
data InvokeOptions = InvokeOptions
  { -- | The configuration that addresses the thread, and a checkpoint when it carries one.
    invokeConfig :: CheckpointConfig
  , -- | The mode of the result: @values@ gives the output channels, another mode its chunks.
    invokeMode :: StreamMode
  , -- | The recursion limit of the run.
    invokeRecursionLimit :: Int
  , -- | The durability mode of the run.
    invokeDurability :: Durability
  , -- | The run identifier, compared with the one of the stored checkpoint.
    invokeRunId :: Maybe Text
  , -- | The cache of task writes, for the nodes that have a cache policy; 'Nothing' for none.
    invokeCache :: Maybe (Cache [(Text, Value)])
  , -- | The replay state a subgraph of a replayed run receives from its parent; 'Nothing' for a
    -- root run, which makes its own when it replays an addressed checkpoint.
    invokeReplay :: Maybe ReplayState
  , -- | Whether the run is the nested loop of a subgraph. A nested run does not suppress the pause
    -- it meets, a question or a breakpoint: it is thrown to the node of the parent that runs it.
    invokeNested :: Bool
  , -- | The checkpoint a subgraph starts from, already chosen by the node that runs it: @Just
    -- (Just t)@ loads @t@, @Just Nothing@ starts from an empty checkpoint, and 'Nothing' lets the run
    -- choose from its configuration and replay state.
    invokeChosen :: Maybe (Maybe (CheckpointTuple Value))
  }

-- | The default options for a thread: mode @values@, a recursion limit of @25@, durability @sync@
-- and no cache.
defaultInvokeOptions :: CheckpointConfig -> InvokeOptions
defaultInvokeOptions config =
  InvokeOptions
    { invokeConfig = config
    , invokeMode = StreamValues
    , invokeRecursionLimit = 25
    , invokeDurability = DurabilitySync
    , invokeRunId = Nothing
    , invokeCache = Nothing
    , invokeReplay = Nothing
    , invokeNested = False
    , invokeChosen = Nothing
    }

-- | The result of an invocation.
data InvokeResult = InvokeResult
  { -- | The output channel values for mode @values@, otherwise the array of chunks.
    invokeValue :: Value
  , -- | The interrupts of a run that paused; empty when it ran to the end.
    invokeInterrupts :: [Interrupt]
  }
  deriving stock (Show)

-- | Run the graph to the end or to a pause, following @invoke@ of @main.py@. The result holds the
-- values of the output channels when the mode is @values@ and the list of chunks for any other mode,
-- together with the interrupts when the run paused. Any other failure, such as the recursion error,
-- is thrown after the loop has exited.
invoke :: Pregel -> InvokeOptions -> LoopInput -> IO InvokeResult
invoke graph options input = do
  (output, chunks, interrupts) <- runGraph graph options [invokeMode options] input
  pure
    InvokeResult
      { invokeValue = if invokeMode options == StreamValues then output else Aeson.toJSON (map snd chunks)
      , invokeInterrupts = interrupts
      }

-- | The options of one stream: the run options and the modes to emit. The mode of the run options
-- is ignored.
data StreamOptions = StreamOptions
  { -- | The options of the run.
    streamRun :: InvokeOptions
  , -- | The modes whose chunks are emitted.
    streamModes :: [StreamMode]
  }

-- | The result of a stream: the chunks in the order the events happened, each tagged with its mode,
-- and the interrupts of a run that paused.
data StreamResult = StreamResult
  { -- | The chunks of the requested modes, in event order.
    streamChunks :: [(StreamMode, Value)]
  , -- | The interrupts of a run that paused; empty when it ran to the end.
    streamInterrupts :: [Interrupt]
  }
  deriving stock (Show)

-- | Run the graph and return the chunks of the requested modes in event order, following @stream@
-- of @main.py@. The modes @values@ and @updates@ are produced; each step emits its @updates@
-- chunks first, then its @values@ chunk. Failures other than an interrupt are thrown.
stream :: Pregel -> StreamOptions -> LoopInput -> IO StreamResult
stream graph options input = do
  (_, chunks, interrupts) <- runGraph graph (streamRun options) (streamModes options) input
  pure (StreamResult chunks interrupts)

-- | Run the graph and hand every chunk to the sink as the run advances, instead of returning the
-- list when the run ends. The sink receives the namespace of the graph that produced the chunk
-- (the empty namespace for this graph, the path of node names for a subgraph), the mode and the
-- chunk, in event order, and the result is the interrupts of a run that paused. Failures other
-- than an interrupt are thrown, after the chunks already sent.
streamTo :: Pregel -> StreamOptions -> ([Text] -> StreamMode -> Value -> IO ()) -> LoopInput -> IO [Interrupt]
streamTo graph options sink input = do
  (_, _, interrupts) <- runGraphIn (StreamLink [] (streamModes options) sink) graph (streamRun options) input
  pure interrupts

-- | The chunks of a run streamed with @subgraphs=True@: each chunk carries the namespace of its
-- graph, and the interrupts of a run that paused.
data SubgraphStreamResult = SubgraphStreamResult
  { -- | The chunks in event order, each with the namespace of its graph, the mode and the chunk.
    subgraphChunks :: [([Text], StreamMode, Value)]
  , -- | The interrupts of a run that paused; empty when it ran to the end.
    subgraphInterrupts :: [Interrupt]
  }
  deriving stock (Show)

-- | Run the graph like 'stream' with @subgraphs=True@: the chunks of the subgraphs the nodes run are
-- included, in the order the events happen, and each carries the namespace of its graph: the empty
-- namespace for the parent and the path of node names for a child. The chunks of a child come before
-- the chunk of the parent node that ran it.
streamSubgraphs :: Pregel -> StreamOptions -> LoopInput -> IO SubgraphStreamResult
streamSubgraphs graph options input = do
  sink <- newIORef []
  let link = StreamLink [] (streamModes options) (\ns mode chunk -> modifyIORef' sink ((ns, mode, chunk) :))
  (_, _, interrupts) <- runGraphIn link graph (streamRun options) input
  collected <- readIORef sink
  pure (SubgraphStreamResult (reverse collected) interrupts)

-- | The shared run of 'invoke' and 'stream': the final output, the chunks of the modes in event
-- order, and the interrupts.
runGraph :: Pregel -> InvokeOptions -> [StreamMode] -> LoopInput -> IO (Value, [(StreamMode, Value)], [Interrupt])
runGraph graph options modes = runGraphIn (StreamLink [] modes (\_ _ _ -> pure ())) graph options

-- | The run of a graph under a stream link: the final output, the chunks of this graph in event
-- order, and the interrupts. The chunks are also sent to the sink of the link with its namespace.
runGraphIn :: StreamLink -> Pregel -> InvokeOptions -> LoopInput -> IO (Value, [(StreamMode, Value)], [Interrupt])
runGraphIn link graph options input = do
  -- a subgraph of a replayed run loads the checkpoint it had before the replayed point
  (config0, fromReplay) <- case (invokeChosen options, invokeReplay options) of
    (Just _, _) -> pure (invokeConfig options, False)
    (Nothing, Nothing) -> pure (invokeConfig options, False)
    (Nothing, Just replay) -> do
      found <- replayCheckpoint replay (pregelSaver graph) (invokeConfig options)
      pure $ case found of
        Right (Just t) -> (tupleConfig t, True)
        _ -> (invokeConfig options, False)
  withLoopLoaded (invokeChosen options) (LoopOptions (pregelSaver graph) config0 (invokeRecursionLimit options)) $ \loop -> do
    chunks <- newIORef []
    replayRef <- newIORef (invokeReplay options)
    cachedRef <- newIORef Set.empty
    let emit mode chunk = when (mode `elem` linkModes link) $ do
          modifyIORef' chunks (<> [(mode, chunk)])
          linkEmit link (linkNamespace link) mode chunk
    loopSetDurability loop (invokeDurability options)
    loopSetTags loop tagsOf
    -- the subgraph loads its checkpoint by identifier and continues it: it is not a replay of its own
    when fromReplay (loopSetAddressed loop False)
    let first =
          FirstOptions
            { firstInput = input
            , firstRunId = invokeRunId options
            , firstSpecs = pregelChannels graph
            , firstInputChannels = pregelInput graph
            , firstTriggerToNodes = triggerMap
            , firstEncode = pregelEncode graph
            }
        tickOpts =
          TickOptions
            { tickNodes = [(graphNodeName n, graphNodeTriggers n) | n <- pregelNodes graph]
            , tickSends = const []
            , tickInterruptBefore = pregelInterruptBefore graph
            , tickDrain = pure Nothing
            , tickEmit = \event -> when debugOn $ case event of
                EventCheckpoint {} -> emitCheckpoint
                EventTask planned -> do
                  step <- loopStep loop
                  channels <- loopChannels loop
                  exe <- plannedExecutable (configOf (twName (plannedWrites planned))) (taskInput graph channels planned) [] planned
                  mapM_ (emit StreamDebug . debugEvent "task" step) (mapDebugTasks [exe])
                EventCachedWrites _ -> pure ()
            }
        debugOn = StreamDebug `elem` linkModes link
        configOf name = defaultRunConfig {configTags = tagsOf name}
        -- the checkpoint event of the checkpoint the loop holds, read back from the saver so that it
        -- agrees with the history entry of the same checkpoint; when the saver does not hold it yet
        -- (durability exit, or a save still running) it describes the checkpoint the loop holds
        emitCheckpoint = do
          config <- loopCheckpointConfig loop
          found <- saverGetTuple (pregelSaver graph) config
          planned <- loopTasks loop
          channels <- loopChannels loop
          held <- loopCheckpoint loop
          metadata <- loopMetadata loop
          pending <- loopPendingWrites loop
          let step m = fromMaybe (-1) (metadataStep m)
          case (found, outputValues graph channels) of
            (Right (Just t), Right values) | checkpointId (tupleCheckpoint t) == checkpointId held ->
              emit StreamDebug . debugEvent "checkpoint" (step (tupleMetadata t)) $
                mapDebugCheckpoint
                  (pregelOutput graph)
                  (runConfigOf (tupleConfig t))
                  (runConfigOf <$> tupleParentConfig t)
                  values
                  (Just (tupleMetadata t))
                  (fromMaybe [] (tuplePendingWrites t))
                  planned
            (Right _, Right values) ->
              emit StreamDebug . debugEvent "checkpoint" (step metadata) $
                mapDebugCheckpoint
                  (pregelOutput graph)
                  (runConfigOf config {configCheckpoint = Just (checkpointId held)})
                  (if isJust (configCheckpoint config) then Just (runConfigOf config) else Nothing)
                  values
                  (Just metadata)
                  pending
                  planned
            _ -> pure ()
        afterOpts =
          AfterTickOptions
            { afterOutput = pregelOutput graph
            , afterEmitValues = emit StreamValues . channelValuesJson
            , afterInterruptAfter = pregelInterruptAfter graph
            , afterDurability = invokeDurability options
            }
        go = do
          more <- tick loop tickOpts
          if more
            then do
              tasks <- loopTasks loop
              -- the tasks the checkpoint holds the writes of are not run again
              runStep loop graph options link replayRef cachedRef [t | t <- tasks, null (twWrites (plannedWrites t))]
              done <- loopTasks loop
              cached <- readIORef cachedRef
              when debugOn $ do
                step <- loopStep loop
                channels <- loopChannels loop
                exes <-
                  mapM
                    ( \p ->
                        (\e -> (e, twWrites (plannedWrites p)))
                          <$> plannedExecutable (configOf (twName (plannedWrites p))) (taskInput graph channels p) [] p
                    )
                    done
                mapM_ (emit StreamDebug . debugEvent "task_result" step) (mapDebugTaskResults (pregelOutput graph) exes)
              mapM_ (emit StreamUpdates) $
                mapOutputUpdates
                  (pregelOutput graph)
                  [ OutputTask (twName w) (hiddenTag `elem` tagsOf (twName w)) (plannedId t `Set.member` cached) (twWrites w)
                  | t <- done
                  , let w = plannedWrites t
                  ]
              afterTick loop afterOpts
              go
            else do
              -- the last saved checkpoint has no task; it is streamed before a recursion error
              when debugOn emitCheckpoint
              loopRaiseOutOfSteps loop
        -- a run that replays an addressed checkpoint hands its subgraphs a replay state
        start = do
          began <- loopFirst loop first
          when (began == StartReplay && isNothing (invokeReplay options)) $
            for_ (configCheckpoint (invokeConfig options)) $ \cid ->
              newReplayState cid >>= writeIORef replayRef . Just
    outcome <- try (start >> go) :: IO (Either SomeException ())
    -- the loop exits whether the run ended, paused or failed: a save still running is awaited and,
    -- under durability exit, the checkpoint and the pending writes are saved now
    exited <- try (loopExit loop) :: IO (Either SomeException ())
    interrupts <- case outcome of
      Right () -> either throwIO (const (pure [])) exited
      Left err -> case raisedInterrupts err of
        Just raised -> do
          status <- loopStatus loop
          when (debugOn && status == StatusInterruptAfter) emitCheckpoint
          -- only the root run suppresses a pause; the nested one hands it to the node of its parent
          either throwIO (const (if invokeNested options then throwIO err else pure raised)) exited
        Nothing -> throwIO err
    channels <- loopChannels loop
    output <- either throwIO pure (outputValues graph channels)
    collected <- readIORef chunks
    pure (output, collected, interrupts)
  where
    triggerMap = triggerMapOf graph
    tagsOf name = maybe [] graphNodeTags (find ((== name) . graphNodeName) (pregelNodes graph))

-- | The JSON form of the values read from the output channels.
channelValuesJson :: ChannelValues -> Value
channelValuesJson (SingleValue v) = fromMaybe Aeson.Null v
channelValuesJson (ManyValues m) = Aeson.toJSON m

-- | The channel-to-nodes trigger map of the graph.
triggerMapOf :: Pregel -> Map Text [Text]
triggerMapOf graph =
  Map.fromListWith (flip (<>)) [(c, [graphNodeName n]) | n <- pregelNodes graph, c <- graphNodeTriggers n]

-- | The values of the output channels of the graph, skipping the empty ones.
outputValues :: Pregel -> Map Text (SomeChannel Value) -> Either LangGraphError Value
outputValues graph channels =
  channelValuesJson <$> readChannels reader (pregelOutput graph) True
  where
    reader name = maybe (Left EmptyChannel) Right (Map.lookup name channels >>= pregelEncode graph)

-- | The state of a thread, following @get_state@ and @_prepare_state_snapshot@ of @main.py@. A
-- configuration without a checkpoint identifier gives the live snapshot: the values include the
-- writes of the tasks that already finished, @next@ names only the tasks still to run and the
-- interrupts are the questions still waiting. A configuration with a checkpoint identifier describes
-- the step as it was: the values at its start, every task of the step and every interrupt it raised.
-- A thread without a checkpoint gives an empty snapshot.
getState :: Pregel -> CheckpointConfig -> IO StateSnapshot
getState graph = getStateWith graph defaultStateOptions

-- | The options of 'getStateWith', following the @subgraphs@ argument of @get_state@.
data StateOptions = StateOptions
  { -- | Carry the snapshot of the subgraph in the task state instead of its configuration.
    stateSubgraphs :: Bool
  , -- | The compiled graphs the nodes run, by node name. A task of such a node carries the
    -- configuration of its subgraph, at the namespace its checkpoints use, or with 'stateSubgraphs'
    -- the state snapshot of the subgraph. The snapshot of a subgraph does not look further down.
    stateSubgraphNodes :: Map Text Pregel
  }

-- | No subgraph node is known, so no task carries a state.
defaultStateOptions :: StateOptions
defaultStateOptions = StateOptions False Map.empty

-- | 'getState' with the task state of the tasks that run a subgraph filled in.
getStateWith :: Pregel -> StateOptions -> CheckpointConfig -> IO StateSnapshot
getStateWith graph options config = do
  found <- saverGetTuple (pregelSaver graph) config
  tuple <- either (throwIO . LoopSaverFailed) pure found
  case tuple of
    Nothing ->
      pure (StateSnapshot (Aeson.object []) [] (runConfigOf config) Nothing Nothing Nothing [] [])
    Just t -> prepareStateSnapshotWith options graph (configCheckpoint config == Nothing) t

-- | The options of 'getStateHistory'.
data HistoryOptions = HistoryOptions
  { -- | Keep only the checkpoints whose metadata holds every entry.
    historyFilter :: Map Text MetadataValue
  , -- | Keep only the checkpoints older than the one this configuration addresses.
    historyBefore :: Maybe CheckpointConfig
  , -- | Keep at most this many checkpoints.
    historyLimit :: Maybe Int
  }

-- | No filter, no cursor and no limit.
defaultHistoryOptions :: HistoryOptions
defaultHistoryOptions = HistoryOptions Map.empty Nothing Nothing

-- | The checkpoints of a thread, newest first, following @get_state_history@ of @main.py@. Every
-- tuple is read before the function returns, so the saver's cursor is not held while the caller
-- walks the history. Each entry describes its checkpoint as it was, with its own configuration, its
-- parent configuration and its metadata.
getStateHistory :: Pregel -> CheckpointConfig -> HistoryOptions -> IO [StateSnapshot]
getStateHistory graph config options = do
  -- a configuration without a namespace lists the root namespace only, not the nested subgraphs
  let rooted = config {configNamespace = Just (fromMaybe (CheckpointNamespace "") (configNamespace config))}
  found <- saverList (pregelSaver graph) (Just rooted) (historyFilter options) (historyBefore options) (historyLimit options)
  tuples <- either (throwIO . LoopSaverFailed) pure found
  mapM (prepareStateSnapshot graph False) tuples

-- | One update of a superstep: the node the values are written as, if named, and the values as
-- pairs of channel and value.
data StateUpdateRequest = StateUpdateRequest
  { -- | The node the update is written as; 'Nothing' asks the engine to infer it.
    updateAsNode :: Maybe Text
  , -- | The values to write, as pairs of channel and value.
    updateValues :: [(Text, Value)]
  }

-- | Write values to a thread as if a node had written them, following @update_state@ of
-- @main.py@. It returns the configuration of the new @update@ checkpoint, whose parent is the
-- checkpoint the configuration addressed.
updateState :: Pregel -> CheckpointConfig -> Maybe Text -> [(Text, Value)] -> IO CheckpointConfig
updateState graph config asNode values = bulkUpdateState graph config [[StateUpdateRequest asNode values]]

-- | Apply supersteps of updates one after the other, following @bulk_update_state@ of @main.py@.
-- Each superstep saves one @update@ checkpoint whose parent is the previous one, the first being
-- the addressed checkpoint. A superstep of several updates needs @as_node@ on each of them; an
-- omitted @as_node@ is the last node that advanced the state and is refused as ambiguous when two
-- nodes advanced it in the same step; an unknown node is refused. The chosen node's writers run, and
-- their writes are applied in one transition. It returns the configuration of the last checkpoint.
bulkUpdateState :: Pregel -> CheckpointConfig -> [[StateUpdateRequest]] -> IO CheckpointConfig
bulkUpdateState graph config supersteps = do
  when (null supersteps || any null supersteps) $ refuse "No updates to apply"
  found <- saverGetTuple (pregelSaver graph) config
  tuple <- either (throwIO . LoopSaverFailed) pure found
  start <- maybe (refuse "No checkpoint to update") pure tuple
  go (tupleConfig start) (tupleCheckpoint start) (tupleMetadata start) supersteps
  where
    refuse :: Text -> IO a
    refuse = throwIO . GraphError . InvalidUpdateError
    nodeNames = map graphNodeName (pregelNodes graph)
    go cfg _ _ [] = pure cfg
    go cfg checkpoint metadata (updates : rest) = do
      restored <- channelsFromCheckpoint (pregelChannels graph) checkpoint (Just (pregelSaver graph)) (Just cfg)
      chans <- either throwIO pure restored
      let channels = Map.fromList [(restoreName sp, c) | c@(SomeChannel sp) <- chans]
      when (length updates > 1 && any ((== Nothing) . updateAsNode) updates) $
        refuse "Passing as_node is required when there are multiple updates in a superstep"
      names <- mapM (resolveNode checkpoint . updateAsNode) updates
      let versions = checkpointChannelVersions checkpoint
          tasks =
            [ WritesSource (PregelTaskWrites [] name (pregelWriters graph name (updateValues u)) [interruptChannel])
            | (name, u) <- zip names updates
            ]
      next <-
        saverNextVersion (pregelSaver graph) (if Map.null versions then Nothing else Just (maximum (Map.elems versions)))
          >>= either (throwIO . LoopSaverFailed) pure
      result <-
        either throwIO pure $
          applyWrites (const next) channels versions (checkpointVersionsSeen checkpoint) (triggerMapOf graph) tasks
      let step = fromMaybe (-1) (metadataStep metadata) + 1
      newId <- newCheckpointId (Just step)
      now <- getCurrentTime
      let newVersions = applyVersions result
          saved =
            checkpoint
              { checkpointId = newId
              , checkpointTimestamp = now
              , checkpointValues = Map.mapMaybe (pregelEncode graph) (applyChannels result)
              , checkpointChannelVersions = newVersions
              , checkpointVersionsSeen = applyVersionsSeen result
              , -- an update does not know which channels the nodes still have to read, so the next
                -- plan scans every node
                checkpointUpdatedChannels = Nothing
              }
          fresh = Map.filterWithKey (\k v -> Map.lookup k versions /= Just v) newVersions
          newMetadata =
            CheckpointMetadata
              { metadataSource = Just SourceUpdate
              , metadataStep = Just step
              , metadataParents = Map.empty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = Map.empty
              , metadataExtra = Map.empty
              }
      cfg' <- saverPut (pregelSaver graph) cfg saved newMetadata fresh >>= either (throwIO . LoopSaverFailed) pure
      go cfg' saved newMetadata rest
    resolveNode _ (Just name)
      | name `elem` nodeNames = pure name
      | otherwise = refuse ("Node " <> name <> " does not exist")
    resolveNode checkpoint Nothing =
      case sort (nub [(v, n) | (n, seen) <- Map.toList (checkpointVersionsSeen checkpoint), n `elem` nodeNames, v <- Map.elems seen]) of
        [] -> case nodeNames of
          [only] -> pure only
          _ -> refuse "Ambiguous update, specify as_node"
        advanced -> case reverse advanced of
          (v1, n1) : (v2, n2) : _ | v1 == v2 && n1 /= n2 -> refuse "Ambiguous update, specify as_node"
          (_, n) : _ -> pure n
          [] -> refuse "Ambiguous update, specify as_node"

-- | Build the snapshot of one checkpoint tuple, live or as the step was.
prepareStateSnapshot :: Pregel -> Bool -> CheckpointTuple Value -> IO StateSnapshot
prepareStateSnapshot = prepareStateSnapshotWith defaultStateOptions

-- | 'prepareStateSnapshot' with the task state of the tasks that run a subgraph filled in.
prepareStateSnapshotWith :: StateOptions -> Pregel -> Bool -> CheckpointTuple Value -> IO StateSnapshot
prepareStateSnapshotWith options graph live t = do
  let checkpoint = tupleCheckpoint t
      pending = fromMaybe [] (tuplePendingWrites t)
      metadata = tupleMetadata t
      ns = maybe "" unCheckpointNamespace (configNamespace (tupleConfig t))
  restored <- channelsFromCheckpoint (pregelChannels graph) checkpoint (Just (pregelSaver graph)) (Just (tupleConfig t))
  chans <- either throwIO pure restored
  let channels = Map.fromList [(restoreName sp, c) | c@(SomeChannel sp) <- chans]
      plan =
        PlanInput
          { planCheckpointId = unCheckpointId (checkpointId checkpoint)
          , planParentNs = ns
          , planStep = fromMaybe (-2) (metadataStep metadata) + 1
          , planNodes = [(graphNodeName n, graphNodeTriggers n) | n <- pregelNodes graph]
          , planVersions = checkpointChannelVersions checkpoint
          , planVersionsSeen = checkpointVersionsSeen checkpoint
          , planAvailable = maybe False channelIsAvailable . (`Map.lookup` channels)
          , planSends = savedSends checkpoint
          , planUpdated = checkpointUpdatedChannels checkpoint
          , planTriggerToNodes = triggerMapOf graph
          }
      tasks = [withStored pending p | p <- prepareNextTasks plan]
      finished p = not (null (twWrites (plannedWrites p)))
      outputNames = case pregelOutput graph of
        SelectOne c -> [c]
        SelectMany cs -> cs
  applied <-
    if live && any finished tasks
      then do
        let versions = checkpointChannelVersions checkpoint
        next <-
          saverNextVersion (pregelSaver graph) (if Map.null versions then Nothing else Just (maximum (Map.elems versions)))
            >>= either (throwIO . LoopSaverFailed) pure
        result <-
          either throwIO pure $
            applyWrites
              (const next)
              channels
              versions
              (checkpointVersionsSeen checkpoint)
              (triggerMapOf graph)
              [WritesSource (plannedWrites p) | p <- tasks, finished p]
        pure (applyChannels result)
      else pure channels
  values <- either throwIO pure (outputValues graph applied)
  let remaining = [p | p <- tasks, not live || not (finished p)]
      raisedBy p = interruptsOf pending (plannedId p)
      taskState p = case Map.lookup (twName (plannedWrites p)) (stateSubgraphNodes options) of
        Nothing -> pure Nothing
        Just sub -> do
          let subConfig =
                (tupleConfig t)
                  { configNamespace = Just (CheckpointNamespace (plannedNamespace p))
                  , configCheckpoint = Nothing
                  }
              asConfig = Just (TaskConfig (runConfigOf subConfig))
          if stateSubgraphs options
            then do
              found <- saverGetTuple (pregelSaver graph) subConfig
              case found of
                Right (Just ct) ->
                  Just . TaskSnapshot
                    <$> prepareStateSnapshotWith options {stateSubgraphNodes = Map.empty} sub {pregelSaver = pregelSaver graph} True ct
                _ -> pure asConfig
            else pure asConfig
      snapshotTask p = do
        state <- taskState p
        pure
          PregelTask
            { pregelTaskId = plannedId p
            , pregelTaskName = twName (plannedWrites p)
            , pregelTaskPath = twPath (plannedWrites p)
            , pregelTaskError = toException . ErrorCall . errorText <$> errorOf pending (plannedId p)
            , pregelTaskInterrupts = raisedBy p
            , pregelTaskState = state
            , pregelTaskResult = taskResult outputNames (twWrites (plannedWrites p))
            }
      waiting = concat [raisedBy p | p <- remaining]
  snapshotTasks <- mapM snapshotTask tasks
  pure
    StateSnapshot
      { stateSnapshotValues = values
      , stateSnapshotNext = [twName (plannedWrites p) | p <- remaining]
      , stateSnapshotConfig = runConfigOf (tupleConfig t)
      , stateSnapshotMetadata = Just metadata
      , stateSnapshotCreatedAt = Nothing
      , stateSnapshotParentConfig = runConfigOf <$> tupleParentConfig t
      , stateSnapshotTasks = snapshotTasks
      , stateSnapshotInterrupts = if live then waiting else concatMap raisedBy tasks
      }
  where
    channelIsAvailable (SomeChannel sp) = channelAvailable (restoreChannel sp)
    -- the writes of the task that the checkpoint stores, without the error, interrupt and resume writes
    withStored pending p =
      p
        { plannedWrites =
            (plannedWrites p)
              { twWrites =
                  [ (pendingChannel w, pendingValue w)
                  | w <- pending
                  , pendingTaskId w == plannedId p
                  , pendingChannel w `notElem` [errorChannel, interruptChannel, resumeChannel]
                  ]
              }
        }

-- | The result of a task: its @return@ write when it has one, otherwise its writes to the output
-- channels. A repeated write to one channel is reported as @{"$writes": [...]}@.
taskResult :: [Text] -> [(Text, Value)] -> Maybe Value
taskResult outputNames writes = case lookup returnChannel writes of
  Just v -> Just v
  Nothing
    | null outputWrites -> Nothing
    | otherwise -> Just (Aeson.toJSON (Map.fromList [(c, collapse vs) | (c, vs) <- grouped]))
  where
    outputWrites = [(c, v) | (c, v) <- writes, c `elem` outputNames]
    grouped = Map.toList (Map.fromListWith (flip (<>)) [(c, [v]) | (c, v) <- outputWrites])
    collapse [v] = v
    collapse vs = Aeson.object ["$writes" Aeson..= vs]

-- | The text of the error write a task recorded, if any.
errorOf :: [PendingWrite Value] -> Text -> Maybe Value
errorOf pending tid =
  case [pendingValue w | w <- pending, pendingTaskId w == tid, pendingChannel w == errorChannel] of
    [] -> Nothing
    vs -> Just (last vs)

-- | The message of a recorded error value.
errorText :: Value -> String
errorText (Aeson.String s) = Text.unpack s
errorText v = show v

-- | The interrupts a task raised, from its last @__interrupt__@ write.
interruptsOf :: [PendingWrite Value] -> Text -> [Interrupt]
interruptsOf pending tid =
  case [pendingValue w | w <- pending, pendingTaskId w == tid, pendingChannel w == interruptChannel] of
    [] -> []
    vs -> case last vs of
      Aeson.Array xs -> [Interrupt (entryValue e) (entryId e) Nothing | e <- toList xs]
      _ -> []
  where
    entryValue (Aeson.Object o) = fromMaybe Aeson.Null (KeyMap.lookup "value" o)
    entryValue v = v
    entryId (Aeson.Object o) = case KeyMap.lookup "id" o of
      Just (Aeson.String s) -> Just s
      _ -> Nothing
    entryId _ = Nothing

-- | The run configuration that addresses a checkpoint.
runConfigOf :: CheckpointConfig -> RunConfig
runConfigOf config =
  defaultRunConfig
    { configConfigurable =
        Map.fromList $
          [ ("thread_id", ConfigText (unThreadId (configThreadId config)))
          , ("checkpoint_ns", ConfigText (maybe "" unCheckpointNamespace (configNamespace config)))
          ]
            <> [("checkpoint_id", ConfigText (unCheckpointId i)) | Just i <- [configCheckpoint config]]
    }

-- | The input a task reads, for the debug events and the cache key: the argument of its @Send@ for
-- a push task, otherwise the stored value of its first trigger channel; @null@ when there is none.
taskInput :: Pregel -> Map Text (SomeChannel Value) -> PlannedTask -> Value
taskInput graph channels planned = case plannedSend planned of
  Just send -> sendArg send
  Nothing ->
    fromMaybe Aeson.Null $
      case twTriggers (plannedWrites planned) of
        c : _ -> Map.lookup c channels >>= pregelEncode graph
        [] -> Nothing

-- | The interrupts an exception carries, if it is the graph interrupt. The interrupt action throws
-- the bare graph error and the runner raises it bare too; a wrapped one is accepted as well.
raisedInterrupts :: SomeException -> Maybe [Interrupt]
raisedInterrupts err = case (fromException err, fromException err) of
  (Just (GraphError (GraphInterrupt raised)), _) -> Just raised
  (_, Just (GraphInterrupt raised)) -> Just raised
  _ -> Nothing

-- | Run the tasks of one step that have no writes yet, together, through the runner: each task
-- runs under its retry policies and its cache, and its writes are committed to the loop as it
-- finishes, so a failing task does not keep a sibling from being recorded. The first failure is
-- thrown once the tasks have stopped, with the error write of the failed task kept in the pending
-- writes. The tasks that interrupted are collected in one graph interrupt.
runStep
  :: PregelLoop
  -> Pregel
  -> InvokeOptions
  -> StreamLink
  -> IORef (Maybe ReplayState)
  -> IORef (Set.Set Text)
  -> [PlannedTask]
  -> IO ()
runStep _ _ _ _ _ _ [] = pure ()
runStep loop graph options link replayRef cachedRef tasks = do
  executables <- mapM (executableOf loop graph options link replayRef cachedRef) tasks
  withBackgroundExecutor $ \submit -> do
    let commitWrites taskId writes = do
          loopPutWrites loop (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}) taskId writes
          -- the writes of a failed or interrupted task are not the output of the task
          unless (any ((`elem` [errorChannel, interruptChannel]) . fst) writes) $
            loopSetTaskWrites loop taskId writes
        runner = newPregelRunner submit commitWrites
    _ <- Runner.tick runner (Runner.TickOptions Nothing [] True) [e | Just e <- executables] (pure ())
    pure ()

-- | The executable form of a planned task: the body of its node run with a context, under the
-- retry policies of the node. The body is looked up in the cache first when the node has a cache
-- policy and the run has a cache. An interrupt the body raises records the answers it already
-- consumed as a @__resume__@ write, so the next run gives the same answers back. A task whose node
-- the graph does not have gives 'Nothing'.
executableOf
  :: PregelLoop
  -> Pregel
  -> InvokeOptions
  -> StreamLink
  -> IORef (Maybe ReplayState)
  -> IORef (Set.Set Text)
  -> PlannedTask
  -> IO (Maybe PregelExecutableTask)
executableOf loop graph options link replayRef cachedRef task =
  for (find ((== nodeName) . graphNodeName) (pregelNodes graph)) $ \node -> do
    interrupts <- tiOf
    channels <- loopChannels loop
    replay <- readIORef replayRef
    calls <- newIORef (0 :: Int)
    writes <- newIORef []
    resuming <- newIORef False
    runResuming <- loopResuming loop
    let subConfig = do
          n <- atomicModifyIORef' calls (\k -> (k + 1, k))
          pure
            (invokeConfig options)
              { configNamespace = Just (CheckpointNamespace (subgraphNamespace (plannedNamespace task) nodeName n))
              , configCheckpoint = Nothing
              }
        context =
          NodeContext
            { nodeRead = \c -> Map.lookup c channels >>= pregelEncode graph
            , nodeInterrupt = tiContext interrupts
            , nodeSaver = pregelSaver graph
            , nodeSubgraphConfig = subConfig
            , nodeStream = link {linkNamespace = linkNamespace link <> [nodeName]}
            , nodeSend = sendArg <$> plannedSend task
            , nodeRun = options
            , nodeReplay = replay
            , nodeResuming = runResuming
            , nodeResumeById = tiResumeById interrupts
            , nodeTakeNull = tiTakeNull interrupts
            }
        input = taskInput graph channels task
        cacheEntry = case (invokeCache options, graphNodeCachePolicy node) of
          (Just cache, Just policy) -> Just (cache, policy, Namespace ["pregel", nodeName], cacheKeyFunc policy input)
          _ -> Nothing
        attempt = do
          hit <- case cacheEntry of
            Just (cache, _, namespace, key) -> cacheLookup cache namespace key
            Nothing -> pure Nothing
          case hit of
            Just stored -> do
              writeIORef writes stored
              modifyIORef' cachedRef (Set.insert (plannedId task))
            Nothing -> do
              result <- try (graphNodeBody node context) :: IO (Either SomeException [(Text, Value)])
              case result of
                Right produced -> do
                  writeIORef writes produced
                  for_ cacheEntry $ \(cache, policy, namespace, key) -> cacheStore cache namespace policy key produced
                Left err -> do
                  when (isJust (raisedInterrupts err)) $ do
                    answers <- readIORef (tiRecorded interrupts)
                    unless (null answers) $ modifyIORef' writes (<> [(resumeChannel, Aeson.toJSON answers)])
                  throwIO err
          pure (NodeUpdate Aeson.Null)
    pure
      PregelExecutableTask
        { execTaskName = nodeName
        , execTaskInput = input
        , execTaskProc = \_ _ -> attempt
        , execTaskWrites = writes
        , execTaskConfig = defaultRunConfig {configTags = graphNodeTags node}
        , execTaskTriggers = twTriggers (plannedWrites task)
        , execTaskRetryPolicies = graphNodeRetryPolicies node
        , execTaskCacheKey = Nothing
        , execTaskId = plannedId task
        , execTaskPath = twPath (plannedWrites task)
        , execTaskWriters = []
        , execTaskSubgraphs = []
        , execTaskScratchpad = Just (tiScratchpad interrupts)
        , execTaskResuming = resuming
        , execTaskInterruptContext = Just (tiContext interrupts)
        }
  where
    nodeName = twName (plannedWrites task)
    tiOf = loopTaskInterrupts loop task
