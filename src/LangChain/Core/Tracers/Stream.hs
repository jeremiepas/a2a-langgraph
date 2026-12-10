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
  , streamEvents
  , StreamError (..)
    -- * Run log driver
  , LogEntry (..)
  , logEntryJSON
  , LogStreamOptions (..)
  , LogStreamHandler (..)
  , RunLogOptions (..)
  , newLogStreamHandler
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
  , logEntryJSON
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
import LangChain.Core.Tracers.Stream.Source (Stream (..), streamOfList)
import LangChain.Core.Tracers.Stream.Uuid (uuid7, uuid7FromNanos)
