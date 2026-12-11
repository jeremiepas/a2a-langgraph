-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The data model of the tracer layer.
--
-- A run records the run identifier, the run name and the run type, the start and
-- end times, the inputs and outputs, the error and the serialized payload, the
-- tags and the extra metadata. Its events are the ordered list of the callback
-- events it raised and its child runs are the runs it spawned. @newRun@ builds a
-- run with its defaults; @runMetadata@ and @runElapsed@ derive the run's
-- metadata and its duration from the recorded fields.
--
-- == What a run is
--
-- A run is one unit of traced work: a model call, a chain, a tool call or a
-- retrieval. Runs form a tree through their parent identifier and their child
-- list, and every run of a tree shares the trace identifier of its root. The
-- tracers build this tree from callback events; this module only defines the
-- record they fill.
module LangChain.Core.Tracers.Schemas
  ( RunType (..)
  , runTypeName
  , runTypeFromName
  , runTypeToken
  , RunEvent (..)
  , Run (..)
  , newRun
  , runMetadata
  , runElapsed
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.UUID (UUID)
import LangChain.Core.Callbacks.Base (RunId (..))

-- | The kind of a run.
--
-- The eight kinds name the run categories the tracer records: a language-model,
-- a chat-model, a chain, a tool, a retriever, an embedding, a prompt or a parser.
data RunType
  = -- | A plain language-model run.
    RunTypeLlm
  | -- | A chat-model run.
    RunTypeChatModel
  | -- | A chain run.
    RunTypeChain
  | -- | A tool run.
    RunTypeTool
  | -- | A retriever run.
    RunTypeRetriever
  | -- | An embedding run.
    RunTypeEmbedding
  | -- | A prompt run.
    RunTypePrompt
  | -- | A parser run.
    RunTypeParser
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The name of a run type.
--
-- The name is the lower-case token the Python tracer stores in its run, such as
-- @\"llm\"@ for 'RunTypeLlm' or @\"chat_model\"@ for 'RunTypeChatModel'.
runTypeName :: RunType -> Text
runTypeName = \case
  RunTypeLlm -> "llm"
  RunTypeChatModel -> "chat_model"
  RunTypeChain -> "chain"
  RunTypeTool -> "tool"
  RunTypeRetriever -> "retriever"
  RunTypeEmbedding -> "embedding"
  RunTypePrompt -> "prompt"
  RunTypeParser -> "parser"

-- | The run type whose name is the given text, if any.
--
-- The lookup fails when the text is not the name of any 'RunType'.
runTypeFromName :: Text -> Maybe RunType
runTypeFromName name = Map.lookup name typeByName
  where
    typeByName = Map.fromList [(runTypeName t, t) | t <- [minBound .. maxBound]]

-- | The token of a run type.
--
-- The token is the lower-case name the console tracer and the OpenTelemetry
-- exporter write, such as @\"llm\"@ or @\"retriever\"@.
runTypeToken :: RunType -> Text
runTypeToken = runTypeName

-- | One event of a run.
--
-- An event carries its name, the time at which it was raised and its optional
-- free-form payload.
data RunEvent = RunEvent
  { runEventName :: !Text
  -- ^ The name of the event.
  , runEventTime :: !UTCTime
  -- ^ The time at which the event was raised.
  , runEventKwargs :: !(Maybe Value)
  -- ^ The payload of the event, when it has one.
  }
  deriving stock (Eq, Show)

-- | One run.
--
-- A run records the run identifier, the run name and the run type, the start
-- and end times, the inputs and outputs, the error, the serialized payload, the
-- tags and the extra metadata. Its events are the ordered list of the callback
-- events it raised, its child runs are the runs it spawned and its trace and
-- dotted-order identifiers locate it in the trace tree.
data Run = Run
  { runId :: !RunId
  -- ^ The identifier of the run.
  , runName :: !Text
  -- ^ The name of the run.
  , runType :: !RunType
  -- ^ The kind of the run.
  , runStartTime :: !UTCTime
  -- ^ The time at which the run started.
  , runEndTime :: !(Maybe UTCTime)
  -- ^ The time at which the run ended, when there is one.
  , runInputs :: !Value
  -- ^ The inputs of the run, as JSON.
  , runOutputs :: !(Maybe Value)
  -- ^ The outputs of the run, as JSON, when there are any.
  , runError :: !(Maybe Text)
  -- ^ The rendered error of the run, when it failed.
  , runSerialized :: !(Maybe Value)
  -- ^ The serialized payload of the run, as JSON, when there is one.
  , runTags :: ![Text]
  -- ^ The tags of the run.
  , runExtra :: !(Map Text Value)
  -- ^ The free-form extra metadata of the run.
  , runEvents :: ![RunEvent]
  -- ^ The events the run raised, in the order they were raised.
  , runReferenceExampleId :: !(Maybe UUID)
  -- ^ The identifier of the reference example of the run, when there is one.
  , runParentId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , runTraceId :: !RunId
  -- ^ The identifier of the trace this run belongs to.
  , runDottedOrder :: !(Maybe Text)
  -- ^ The dotted order of the run in the trace tree, when there is one.
  , runChildRuns :: ![Run]
  -- ^ The runs the run spawned.
  }
  deriving stock (Eq, Show)

-- | Build a run from its identifier, name, type and inputs with the default
-- fields.
--
-- The start time is now, the trace identifier is the run's own identifier, and
-- its tags, extra metadata, events, child runs, output, error, serialized
-- payload, end time, reference example identifier, parent identifier and dotted
-- order are all empty or absent.
newRun :: RunId -> Text -> RunType -> Value -> IO Run
newRun identifier name kind inputs = do
  now <- getCurrentTime
  pure
    Run
      { runId = identifier
      , runName = name
      , runType = kind
      , runStartTime = now
      , runEndTime = Nothing
      , runInputs = inputs
      , runOutputs = Nothing
      , runError = Nothing
      , runSerialized = Nothing
      , runTags = []
      , runExtra = Map.empty
      , runEvents = []
      , runReferenceExampleId = Nothing
      , runParentId = Nothing
      , runTraceId = identifier
      , runDottedOrder = Nothing
      , runChildRuns = []
      }

-- | The metadata of a run.
--
-- The metadata is the @"metadata"@ entry of the run's extra metadata, or the
-- empty map when the run has no such entry.
runMetadata :: Run -> Map Text Value
runMetadata run = case Map.lookup "metadata" (runExtra run) of
  Just (Object object) ->
    Map.fromList [(toText key, value) | (key, value) <- KeyMap.toList object]
  _ -> Map.empty

-- | The elapsed time of a run.
--
-- The elapsed time is the run's end time minus its start time when the run has
-- ended, and 'Nothing' otherwise.
runElapsed :: Run -> Maybe NominalDiffTime
runElapsed run
  | Just end <- runEndTime run = Just (diffUTCTime end (runStartTime run))
  | otherwise = Nothing
