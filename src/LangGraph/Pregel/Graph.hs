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
-- | The compiled graph and its public operations: invoke, stream, state, history and update.
module LangGraph.Pregel.Graph
  ( RunStart (..)
  , selectRunStart
  , NodeContext (..)
  , GraphNode (..)
  , Pregel (..)
  , InvokeOptions (..)
  , defaultInvokeOptions
  , InvokeResult (..)
  , invoke
  , StreamOptions (..)
  , StreamResult (..)
  , stream
  ) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Channels.Checkpoint (SomeChannel)
import LangGraph.Checkpoint.Base (CheckpointConfig, CheckpointSaver)
import LangGraph.Errors (LangGraphError (EmptyChannel, GraphError))
import LangGraph.Interrupt (InterruptContext)
import LangGraph.Pregel.Algo (BreakpointSelector, PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.IO
  ( ChannelSelector
  , ChannelValues (..)
  , OutputTask (..)
  , mapOutputUpdates
  , readChannels
  )
import LangGraph.Pregel.Loop
  ( AfterTickOptions (..)
  , FirstOptions (..)
  , LoopInput
  , LoopOptions (..)
  , PregelLoop
  , PutWritesOptions (..)
  , TaskInterrupts (..)
  , TickOptions (..)
  , afterTick
  , loopChannels
  , loopExit
  , loopFailTask
  , loopFirst
  , loopInterrupt
  , loopPutWrites
  , loopRaiseOutOfSteps
  , loopSetDurability
  , loopSetTaskWrites
  , loopTaskInterrupts
  , loopTasks
  , tick
  , withLoop
  )
import LangGraph.Pregel.Start (RunStart (..), selectRunStart)
import LangGraph.Types (Durability (..), GraphError (..), Interrupt, StreamMode (..), Value)

-- | What a node body sees while it runs: the channels as the step started and the context through
-- which it asks questions with the interrupt action.
data NodeContext = NodeContext
  { -- | Read a channel by name; 'Nothing' when it is empty.
    nodeRead :: Text -> Maybe Value
  , -- | The context to call the interrupt action with.
    nodeInterrupt :: InterruptContext
  }

-- | A node of the graph: its name, the channels it subscribes to, and its body, which returns the
-- writes of the task as pairs of channel and value.
data GraphNode = GraphNode
  { -- | The name of the node.
    graphNodeName :: Text
  , -- | The channels whose new versions trigger the node.
    graphNodeTriggers :: [Text]
  , -- | The body of the node.
    graphNodeBody :: NodeContext -> IO [(Text, Value)]
  }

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
  }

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
  }

-- | The default options for a thread: mode @values@, a recursion limit of @25@ and durability @sync@.
defaultInvokeOptions :: CheckpointConfig -> InvokeOptions
defaultInvokeOptions config =
  InvokeOptions
    { invokeConfig = config
    , invokeMode = StreamValues
    , invokeRecursionLimit = 25
    , invokeDurability = DurabilitySync
    , invokeRunId = Nothing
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

-- | The shared run of 'invoke' and 'stream': the final output, the chunks of the modes in event
-- order, and the interrupts.
runGraph :: Pregel -> InvokeOptions -> [StreamMode] -> LoopInput -> IO (Value, [(StreamMode, Value)], [Interrupt])
runGraph graph options modes input =
  withLoop (LoopOptions (pregelSaver graph) (invokeConfig options) (invokeRecursionLimit options)) $ \loop -> do
    chunks <- newIORef []
    let emit mode chunk = when (mode `elem` modes) $ modifyIORef' chunks (<> [(mode, chunk)])
    loopSetDurability loop (invokeDurability options)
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
            , tickEmit = const (pure ())
            }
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
              mapM_ (runTask loop graph) tasks
              done <- loopTasks loop
              mapM_ (emit StreamUpdates) $
                mapOutputUpdates
                  (pregelOutput graph)
                  [OutputTask (twName w) False False (twWrites w) | t <- done, let w = plannedWrites t]
              afterTick loop afterOpts
              go
            else loopRaiseOutOfSteps loop
    outcome <- try (loopFirst loop first >> go) :: IO (Either LangGraphError ())
    loopExit loop
    interrupts <- case outcome of
      Right () -> pure []
      Left (GraphError (GraphInterrupt raised)) -> pure raised
      Left err -> throwIO err
    channels <- loopChannels loop
    let reader name = maybe (Left EmptyChannel) Right (Map.lookup name channels >>= pregelEncode graph)
    read' <- either throwIO pure (readChannels reader (pregelOutput graph) True)
    collected <- readIORef chunks
    pure (channelValuesJson read', collected, interrupts)
  where
    channelValuesJson :: ChannelValues -> Value
    channelValuesJson (SingleValue v) = fromMaybe Aeson.Null v
    channelValuesJson (ManyValues m) = Aeson.toJSON m

    triggerMap :: Map Text [Text]
    triggerMap = Map.fromListWith (flip (<>)) [(c, [graphNodeName n]) | n <- pregelNodes graph, c <- graphNodeTriggers n]

-- | Run the node of a planned task and record its writes. A task that already has writes (handed
-- back from the pending writes of the checkpoint) is not run again. An interrupt raised by the body
-- is persisted and pauses the run; any other failure is recorded as the error write of the task and
-- thrown, so the committed writes of the sibling tasks stay for the resume.
runTask :: PregelLoop -> Pregel -> PlannedTask -> IO ()
runTask loop graph task =
  unless (not (null (twWrites (plannedWrites task)))) $
    forM_ (find ((== twName (plannedWrites task)) . graphNodeName) (pregelNodes graph)) $ \node -> do
      interrupts <- loopTaskInterrupts loop task
      channels <- loopChannels loop
      let context = NodeContext (\name -> Map.lookup name channels >>= pregelEncode graph) (tiContext interrupts)
      result <- try (graphNodeBody node context) :: IO (Either SomeException [(Text, Value)])
      case result of
        Right writes -> do
          loopPutWrites loop (PutWritesOptions {putFinalize = const id, putEmitOutput = \_ _ -> pure ()}) (plannedId task) writes
          loopSetTaskWrites loop (plannedId task) writes
        Left err -> case raisedInterrupts err of
          Just raised -> loopInterrupt loop task interrupts raised
          Nothing -> loopFailTask loop (plannedId task) (Aeson.toJSON (show err)) >> throwIO err
  where
    -- the interrupt action throws the bare graph error; a wrapped one is accepted too
    raisedInterrupts :: SomeException -> Maybe [Interrupt]
    raisedInterrupts err = case (fromException err, fromException err) of
      (Just (GraphError (GraphInterrupt raised)), _) -> Just raised
      (_, Just (GraphInterrupt raised)) -> Just raised
      _ -> Nothing
