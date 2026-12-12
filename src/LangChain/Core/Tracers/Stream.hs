-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The event stream and the run log of a LangChain call, as pull streams.
--
-- This module is the one place later changes import the stream names from; they
-- reuse these names and do not define a second 'Stream' or a second
-- 'EventFilter'.
--
-- A pull stream has one operation, a read that returns the next item in 'IO'.
-- The drivers pull one chunk of the call per read, so nothing runs ahead of the
-- reader and a consumer that stops reading stops the call. The run log keeps
-- the @original@ format only: the root state and one entry per sub-run, rebuilt
-- by JSON patch operations. The 'Stream' here is separate from the engine
-- stream of @a2a-langgraph-streaming@: that one carries typed graph parts, this
-- one carries events or run log patches, and both are read with the same
-- one-item read.
module LangChain.Core.Tracers.Stream
  ( -- * Pull stream
    Stream (..)
  , streamOfList
    -- * Event record
  , EventValue (..)
  , EventData (..)
  , ToolCallRef (..)
  , StreamEvent (..)
  , streamEventJSON
    -- * Filter
  , EventFilter (..)
  , defaultEventFilter
  , includeEvent
  , includeRun
    -- * Streaming handler protocol
  , StreamingHandler (..)
    -- * Configuration
  , addConfigHandler
  , configWithRunId
    -- * Memory channel
  , MemoryStream
  , newMemoryStream
  , memorySend
  , memoryClose
  , memoryReceive
  , memoryDrain
    -- * Run log patches
  , PatchOp (..)
  , LogOperation (..)
  , PatchError (..)
  , RunLogPatch (..)
  , RunLog (..)
  , applyOperation
  , applyPatch
  , combinePatches
  , combineLog
  , diffValues
  , addJsonValues
  , logOperationJSON
    -- * Event stream driver
  , EventStreamHandler (..)
  , EventStreamOptions (..)
  , newEventStreamHandler
  , eventStreamingHandler
  , streamEvents
  , StreamError (..)
    -- * Run log driver
  , LogEntry (..)
  , logEntryJSON
  , LogStreamOptions (..)
  , LogStreamHandler (..)
  , RunLogOptions (..)
  , defaultRunLogOptions
  , newLogStreamHandler
  , logStreamingHandler
  , streamRunLog
  , streamRunLogs
    -- * Identifiers
  , uuid7
  , uuid7FromNanos
  ) where

import LangChain.Core.Tracers.Stream.Event
  ( EventStreamHandler (..)
  , EventStreamOptions (..)
  , StreamError (..)
  , addConfigHandler
  , configWithRunId
  , eventStreamingHandler
  , newEventStreamHandler
  , streamEvents
  )
import LangChain.Core.Tracers.Stream.Filter
  ( EventFilter (..)
  , defaultEventFilter
  , includeEvent
  , includeRun
  )
import LangChain.Core.Tracers.Stream.Log
  ( LogEntry (..)
  , LogStreamHandler (..)
  , LogStreamOptions (..)
  , RunLogOptions (..)
  , defaultRunLogOptions
  , logEntryJSON
  , logStreamingHandler
  , newLogStreamHandler
  , streamRunLog
  , streamRunLogs
  )
import LangChain.Core.Tracers.Stream.Memory
  ( MemoryStream
  , memoryClose
  , memoryDrain
  , memoryReceive
  , memorySend
  , newMemoryStream
  )
import LangChain.Core.Tracers.Stream.Patch
  ( LogOperation (..)
  , PatchError (..)
  , PatchOp (..)
  , RunLog (..)
  , RunLogPatch (..)
  , addJsonValues
  , applyOperation
  , applyPatch
  , combineLog
  , combinePatches
  , diffValues
  , logOperationJSON
  )
import LangChain.Core.Tracers.Stream.Schema
  ( EventData (..)
  , EventValue (..)
  , StreamEvent (..)
  , ToolCallRef (..)
  , streamEventJSON
  )
import LangChain.Core.Tracers.Stream.Protocol (StreamingHandler (..))
import LangChain.Core.Tracers.Stream.Source (Stream (..), streamOfList)
import LangChain.Core.Tracers.Stream.Uuid (uuid7, uuid7FromNanos)
