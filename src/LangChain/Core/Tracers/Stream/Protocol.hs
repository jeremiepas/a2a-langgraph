-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The streaming callback handler protocol of @_streaming.py@.
--
-- A streaming handler is a callback handler that also carries one operation:
-- it takes a run identifier and a stream of output chunks and returns a stream
-- of the same chunks. The event stream handler and the run log handler both
-- implement it. A runnable that streams its output passes that output through
-- the tap of every streaming handler of its run, so the handler sees each chunk
-- as the reader pulls it. The tap is a pull: it requests a chunk only when its
-- own reader reads, so it never runs ahead of the consumer.
module LangChain.Core.Tracers.Stream.Protocol
  ( StreamingHandler (..)
  ) where

import Data.Aeson (Value)
import LangChain.Core.Callbacks.Base (CallbackHandler, RunId)
import LangChain.Core.Tracers.Stream.Source (Stream)

-- | A callback handler with an output tap.
data StreamingHandler = StreamingHandler
  { streamingCallbacks :: CallbackHandler
  -- ^ The handler a run's callback manager dispatches events to.
  , streamingTapOutput :: RunId -> Stream Value -> IO (Stream Value)
  -- ^ Tap the output of a run: the result yields the same chunks, in order,
  -- and the handler observes each one as it is read.
  }
