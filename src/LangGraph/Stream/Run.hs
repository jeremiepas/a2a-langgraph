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
-- | The run stream: projections, results, abort and interleave.
module LangGraph.Stream.Run
  ( RunStream
  , newRunStream
  , newRunStreamClosing
  , withRunStream
  , runMux
  , runAbort
  , runPull
  , runExtensions
  , runEvents
  , runOutput
  , runInterrupted
  , runInterrupts
  , ProjectionError (..)
  , lookupProjection
  , interleave
  ) where

import Control.Applicative ((<|>))
import Control.Exception (Exception, SomeException, bracket, finally, onException, throwIO, try)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import Data.Typeable (Typeable)
import LangGraph.Stream.Channel
  ( ChannelRead (..)
  , StreamChannel
  , channelSubscribeStamped
  , channelUnsubscribe
  )
import LangGraph.Stream.Mux
  ( Projection
  , StreamMux
  , StreamTransformer (..)
  , TransformerFactory
  , muxClose
  , muxFail
  , muxLog
  , muxProjections
  , muxPush
  , muxSetPump
  , muxTransformers
  , newStreamMux
  , projectionChannel
  )
import LangGraph.Stream.Source (Stream (..))
import LangGraph.Stream.Types
  ( Namespace
  , PartPayload (..)
  , ProtocolEvent
  , StreamPart (..)
  , convertToProtocolEvent
  )
import LangGraph.Types (Interrupt, Value)

-- | Where the run is: still pulling, ended normally, or ended with an error.
data Phase = Running | Ended | Errored SomeException

-- | A run stream: the multiplexer that holds the projections and the main log,
-- and the pull action that advances the graph. Nothing runs until a consumer
-- calls 'runPull'; no thread is created.
data RunStream = RunStream
  { runMux :: StreamMux
  -- ^ The root multiplexer of the run.
  , runPull :: IO Bool
  -- ^ Advance the graph by at most one part, route it through the multiplexer
  -- and say whether a part was pulled. At the end of the source the run is
  -- closed and the result is 'False' from then on. When the source raises, the
  -- run is failed, the error is re-raised, and every later pull re-raises it.
  , runAbort :: IO ()
  -- ^ Abort the run: idempotent, closes the graph source, the multiplexer, every
  -- projection and the raw log. After it the raw log ends and a pull returns
  -- 'False'. Leaving 'withRunStream' calls it.
  , runTracked :: IORef Tracked
  -- ^ The output and interrupt state, kept from the @values@ parts at the run's
  -- own scope whether or not a @values@ projection is registered.
  }

-- | The state kept from the @values@ parts at the run's own scope.
data Tracked = Tracked
  { trackedOutput :: Maybe Value
  -- ^ The last whole-state snapshot seen.
  , trackedInterrupts :: [Interrupt]
  -- ^ The interrupts seen, in arrival order.
  }

-- | Pull until the source ends. A source error is re-raised by the pull.
drive :: RunStream -> IO ()
drive run = do
  more <- runPull run
  when more (drive run)

-- | Drive the run to completion and return its final output: the last whole
-- state of a @values@ part at the run's own scope, or 'Nothing' when there was
-- none. Re-raises the error the run ended with.
runOutput :: RunStream -> IO (Maybe Value)
runOutput run = drive run *> (trackedOutput <$> readIORef (runTracked run))

-- | Drive the run to completion and say whether it was interrupted. Re-raises
-- the error the run ended with.
runInterrupted :: RunStream -> IO Bool
runInterrupted run = not . null <$> runInterrupts run

-- | Drive the run to completion and return the interrupts it saw, in arrival
-- order. Re-raises the error the run ended with.
runInterrupts :: RunStream -> IO [Interrupt]
runInterrupts run = drive run *> (trackedInterrupts <$> readIORef (runTracked run))

-- | The projections of the run by key, as an immutable map: the extensions of
-- the run.
runExtensions :: RunStream -> Map Text Projection
runExtensions = muxProjections . runMux

-- | The main event log of the run, numbered by the root multiplexer.
runEvents :: RunStream -> StreamChannel ProtocolEvent
runEvents = muxLog . runMux

-- | A failed projection lookup.
data ProjectionError
  = -- | No transformer contributed the projection: the asked name, then the
    -- registered projection names.
    MissingProjection Text [Text]
  | -- | The projection exists but holds items of another type than the one asked.
    ProjectionTypeMismatch Text
  deriving stock (Eq, Show)

instance Exception ProjectionError

-- | Find a projection by name at the item type @a@. The same channel is
-- reachable through 'runExtensions' under that name, so a native key
-- contributed by any transformer resolves here. Fails with
-- 'MissingProjection', listing the registered names, when the name is absent,
-- and with 'ProjectionTypeMismatch' when the item type differs.
lookupProjection :: Typeable a => Text -> RunStream -> IO (StreamChannel a)
lookupProjection name run =
  case Map.lookup name registered of
    Nothing -> throwIO (MissingProjection name (Map.keys registered))
    Just p -> maybe (throwIO (ProjectionTypeMismatch name)) pure (projectionChannel p)
  where
    registered = runExtensions run

-- | Interleave the named projections, which share the item type @a@, in the
-- order their items were pushed, not in round-robin order: every item carries
-- the stamp its push took from the multiplexer, and the merge yields the lowest
-- stamp first. Each item comes with the name of its projection.
--
-- Every name is resolved before anything is subscribed, so an unknown name
-- fails with 'MissingProjection' and a name of another item type with
-- 'ProjectionTypeMismatch' before an item is yielded. The channels are then
-- subscribed; the subscriptions are released when the stream ends or raises.
-- When a channel failed, the items already available are yielded first and the
-- error is raised after them. The graph advances, one part per pull, only when
-- no item is available.
interleave :: Typeable a => [Text] -> RunStream -> IO (Stream (Text, a))
interleave names run = do
  channels <- mapM (\n -> (,) n <$> lookupProjection n run) names
  let release = mapM_ (channelUnsubscribe . snd) channels
  pulls <-
    ( do
        subs <- mapM (\(n, ch) -> (,) n <$> channelSubscribeStamped ch) channels
        pure subs
      )
      `onException` release
  buffer <- newIORef []
  failure <- newIORef Nothing
  finished <- newIORef False
  let tryAny :: IO b -> IO (Either SomeException b)
      tryAny = try
      drainOne (n, pull) = do
        r <- tryAny pull
        case r of
          Left e -> modifyIORef' failure (<|> Just e) >> pure []
          Right (ChannelItem (s, x)) -> ((s, (n, x)) :) <$> drainOne (n, pull)
          Right _ -> pure []
      drainAll = do
        items <- concat <$> mapM drainOne pulls
        writeIORef buffer (sortOn fst items)
        pure (not (null items))
      next = do
        buf <- readIORef buffer
        case buf of
          ((_, item) : rest) -> writeIORef buffer rest >> pure (Just item)
          [] -> do
            got <- drainAll
            if got
              then next
              else do
                err <- readIORef failure
                done <- readIORef finished
                case err of
                  Just e -> release >> throwIO e
                  Nothing
                    | done -> release >> pure Nothing
                    | otherwise -> do
                        r <- tryAny (runPull run)
                        case r of
                          Left e -> modifyIORef' failure (<|> Just e)
                          Right False -> writeIORef finished True
                          Right True -> pure ()
                        next
  pure (Stream next)

-- | Build the run stream of a source of parts. The multiplexer is built at the
-- given scope from the transformer factories and its pump is the pull action, so
-- a child multiplexer advances the same source. Building pulls nothing: the
-- source is read only when a consumer calls 'runPull'.
newRunStream :: Namespace -> [TransformerFactory StreamMux] -> Stream StreamPart -> IO RunStream
newRunStream scope factories = newRunStreamClosing scope factories (pure ())

-- | Like 'newRunStream', with the action that closes the graph source. The
-- action is run once, by 'runAbort', when the run is aborted before it ended.
newRunStreamClosing
  :: Namespace -> [TransformerFactory StreamMux] -> IO () -> Stream StreamPart -> IO RunStream
newRunStreamClosing scope factories closeSource source = do
  mux <- newStreamMux scope factories
  mapM_ (`stBind` mux) (muxTransformers mux)
  phase <- newIORef Running
  tracked <- newIORef (Tracked Nothing [])
  let pull = pullOnce scope tracked mux phase source
  muxSetPump mux pull
  pure RunStream {runMux = mux, runPull = pull, runTracked = tracked, runAbort = abortRun mux phase closeSource}

-- | Abort a run still running: mark it ended, close the source, then close the
-- multiplexer, whatever the source close does. A run that already ended or
-- failed, or was already aborted, is left alone.
abortRun :: StreamMux -> IORef Phase -> IO () -> IO ()
abortRun mux phase closeSource = do
  current <- readIORef phase
  case current of
    Running -> do
      writeIORef phase Ended
      closeSource `finally` muxClose mux
    _ -> pure ()

-- | Run an action with a run stream and abort the run when the action leaves,
-- normally or by an exception.
withRunStream :: IO RunStream -> (RunStream -> IO a) -> IO a
withRunStream acquire = bracket acquire runAbort

-- | One pull: read at most one part from the source and route it.
pullOnce :: Namespace -> IORef Tracked -> StreamMux -> IORef Phase -> Stream StreamPart -> IO Bool
pullOnce scope tracked mux phase source = do
  current <- readIORef phase
  case current of
    Ended -> pure False
    Errored e -> throwIO e
    Running -> do
      next <- try (streamNext source)
      case next of
        Left e -> do
          writeIORef phase (Errored e)
          muxFail mux e
          throwIO e
        Right Nothing -> do
          writeIORef phase Ended
          muxClose mux
          pure False
        Right (Just part) -> do
          case part of
            StreamPart ns (PayloadValues state ints)
              | ns == scope ->
                  modifyIORef' tracked $ \t ->
                    t {trackedOutput = Just state, trackedInterrupts = trackedInterrupts t <> ints}
            _ -> pure ()
          ev <- convertToProtocolEvent part
          _ <- muxPush mux ev
          pure True
