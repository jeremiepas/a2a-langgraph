-- | The helpers shared by the callback test modules: the scenario identifiers,
-- the sample event metadata, a recording handler, the capture of standard
-- output and the sample run records.
module LangChain.Core.Callbacks.TestSupport
  ( scenarioRunId
  , scenarioParentRunId
  , emptyEventMeta
  , sampleEventMeta
  , recordingHandler
  , captureStdout
  , sampleRunManager
  , runManagerWithHandlers
  , sampleListenerRun
  ) where

import Control.Exception (finally)
import Data.Aeson (Value (String))
import qualified Data.ByteString as ByteString
import Data.IORef (IORef, modifyIORef')
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent
  , CallbackHandler (..)
  , EventMeta (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Manager (RunManager (..))
import LangChain.Core.Callbacks.RootListeners (Run (..))
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, hFlush, openBinaryTempFile, stdout)

-- | The run identifier of the scenarios.
scenarioRunId :: RunId
scenarioRunId = RunId "00000000-0000-0000-0000-000000000007"

-- | The parent run identifier of the sample events.
scenarioParentRunId :: RunId
scenarioParentRunId = RunId "00000000-0000-0000-0000-000000000001"

-- | The metadata of a sample run with the scenario identifier and no parent,
-- tags or metadata.
emptyEventMeta :: EventMeta
emptyEventMeta =
  EventMeta
    { eventRunId = scenarioRunId
    , eventParentRunId = Nothing
    , eventTags = []
    , eventMetadata = Map.empty
    , eventName = Nothing
    , eventRunType = Nothing
    , eventToolCallId = Nothing
    }

-- | The metadata of a sample event with the scenario identifier, its parent,
-- the tag @alpha@ and the metadata @user_id@ @U1@.
sampleEventMeta :: EventMeta
sampleEventMeta =
  EventMeta
    { eventRunId = scenarioRunId
    , eventParentRunId = Just scenarioParentRunId
    , eventTags = ["alpha"]
    , eventMetadata = Map.fromList [("user_id", String "U1")]
    , eventName = Nothing
    , eventRunType = Nothing
    , eventToolCallId = Nothing
    }

-- | A handler that appends every event it receives to a reference.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler eventsRef =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event -> modifyIORef' eventsRef (event :)
    }

-- | Run an action with standard output redirected to a temporary file, and
-- answer the action result together with the captured text.
captureStdout :: IO a -> IO (a, Text)
captureStdout action = do
  temporaryDirectory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporaryDirectory "callback-spec"
  previous <- hDuplicate stdout
  hDuplicateTo handle stdout
  result <- action `finally` do
    hFlush stdout
    hDuplicateTo previous stdout
    hClose previous
    hClose handle
  bytes <- ByteString.readFile path
  removeFile path
  pure (result, TextEncoding.decodeUtf8 bytes)

-- | A run manager of the scenario run with no handler and no inherited value.
sampleRunManager :: RunManager
sampleRunManager = runManagerWithHandlers []

-- | A run manager of the scenario run with the given handlers and no
-- inherited value.
runManagerWithHandlers :: [CallbackHandler] -> RunManager
runManagerWithHandlers handlers =
  RunManager
    { runManagerId = scenarioRunId
    , runManagerParentId = Nothing
    , runManagerHandlers = handlers
    , runManagerInheritableHandlers = []
    , runManagerTags = []
    , runManagerInheritableTags = []
    , runManagerMetadata = Map.empty
    , runManagerInheritableMetadata = Map.empty
    , runManagerLog = \_ -> pure ()
    }

-- | A run of the root-listener tracer with the given identifier and parent
-- and no failure or output.
sampleListenerRun :: RunId -> Maybe RunId -> Run
sampleListenerRun identifier parent =
  Run
    { runId = identifier
    , runParentId = parent
    , runError = Nothing
    , runOutputs = Nothing
    , runChildRuns = []
    }
