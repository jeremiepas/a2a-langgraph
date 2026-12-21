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
-- | The data projections: values, updates, custom, checkpoints, debug, tasks
-- and messages.
module LangGraph.Stream.Transformers
  ( ValuesTracker (..)
  , newValuesTransformer
  , valuesTransformer
  ) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import LangGraph.Stream.Channel (StreamChannel, channelPush, newChannel)
import LangGraph.Stream.Mux
  ( Projection (..)
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  )
import LangGraph.Stream.Types
  ( EventData (..)
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  )
import LangGraph.Types (Interrupt, StreamMode (..), Value)

-- | What the @values@ transformer recorded at the run's own scope.
data ValuesTracker = ValuesTracker
  { valuesLatest :: IO (Maybe Value)
  -- ^ The last whole-state snapshot seen, the output of the run.
  , valuesInterrupted :: IO Bool
  -- ^ Whether any @values@ event carried an interrupt.
  , valuesInterrupts :: IO [Interrupt]
  -- ^ The interrupts seen, in arrival order.
  }

-- | Build the @values@ transformer for a scope together with its tracker. It
-- captures only @values@ parts whose namespace equals the scope, pushes the
-- whole state on the @values@ projection, records the interrupt flag and
-- payloads, and keeps every event in the main log.
newValuesTransformer :: Namespace -> IO (ValuesTracker, StreamTransformer mux)
newValuesTransformer (Namespace scope) = do
  ch <- newChannel "values" :: IO (StreamChannel Value)
  latest <- newIORef Nothing
  interrupts <- newIORef ([] :: [Interrupt])
  let process ev = do
        case (eventData ev, eventNamespace ev == scope) of
          (EventPart (PayloadValues state ints), True) -> do
            writeIORef latest (Just state)
            modifyIORef' interrupts (<> ints)
            channelPush ch state
          _ -> pure ()
        pure True
      tracker =
        ValuesTracker
          { valuesLatest = readIORef latest
          , valuesInterrupted = not . null <$> readIORef interrupts
          , valuesInterrupts = readIORef (interrupts :: IORef [Interrupt])
          }
  pure
    ( tracker
    , (baseTransformer "values")
        { stModes = [StreamValues]
        , stNative = True
        , stInit = pure (Map.singleton "values" (Projection ch))
        , stProcess = process
        }
    )

-- | The @values@ transformer as a factory for the multiplexer.
valuesTransformer :: TransformerFactory mux
valuesTransformer scope = snd <$> newValuesTransformer scope
