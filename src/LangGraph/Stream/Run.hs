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
  , runMux
  , runPull
  , runExtensions
  , runEvents
  ) where

import Control.Exception (SomeException, throwIO, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map (Map)
import Data.Text (Text)
import LangGraph.Stream.Channel (StreamChannel)
import LangGraph.Stream.Mux
  ( Projection
  , StreamMux
  , TransformerFactory
  , muxClose
  , muxFail
  , muxLog
  , muxProjections
  , muxPush
  , muxSetPump
  , newStreamMux
  )
import LangGraph.Stream.Source (Stream (..))
import LangGraph.Stream.Types (Namespace, ProtocolEvent, StreamPart, convertToProtocolEvent)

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
  }

-- | The projections of the run by key, as an immutable map: the extensions of
-- the run.
runExtensions :: RunStream -> Map Text Projection
runExtensions = muxProjections . runMux

-- | The main event log of the run, numbered by the root multiplexer.
runEvents :: RunStream -> StreamChannel ProtocolEvent
runEvents = muxLog . runMux

-- | Build the run stream of a source of parts. The multiplexer is built at the
-- given scope from the transformer factories and its pump is the pull action, so
-- a child multiplexer advances the same source. Building pulls nothing: the
-- source is read only when a consumer calls 'runPull'.
newRunStream :: Namespace -> [TransformerFactory StreamMux] -> Stream StreamPart -> IO RunStream
newRunStream scope factories source = do
  mux <- newStreamMux scope factories
  phase <- newIORef Running
  let pull = pullOnce mux phase source
  muxSetPump mux pull
  pure RunStream {runMux = mux, runPull = pull}

-- | One pull: read at most one part from the source and route it.
pullOnce :: StreamMux -> IORef Phase -> Stream StreamPart -> IO Bool
pullOnce mux phase source = do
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
          ev <- convertToProtocolEvent part
          _ <- muxPush mux ev
          pure True
