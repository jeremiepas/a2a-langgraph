-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The run builder of the tracer layer.
--
-- The module is the Haskell form of @langchain_core/tracers/core.py@: it creates
-- a run for a start event, attaches it to its parent, completes it with its
-- outputs or its error, records the token and retry events and refuses to touch
-- a run that is not live or whose type is not the one an event expects.
--
-- The module was expected from @a2a-langgraph-core-chat-model-stream@. That
-- change records @tracers/core.py@ as out of its scope and names this change as
-- its owner, so the run builder is implemented here: the move is recorded by
-- this header and by the @Tracers.Core@ entry of the exposed modules.
module LangChain.Core.Tracers.Core
  ( TracerCore
  , newTracerCore
  , coreRunMap
  , coreOrderMap
  , coreExternalRunIds
  , startTrace
  , endTrace
  , finishRun
  , TracerError (..)
  , tracerErrorMessage
  , getRun
  , createLlmRun
  , createChainRun
  , createToolRun
  , createRetrievalRun
  , completeLlmRun
  , completeChainRun
  , completeToolRun
  , completeRetrievalRun
  , erroredLlmRun
  , erroredChainRun
  , erroredToolRun
  , erroredRetrievalRun
  , onLlmError
  , onChainError
  , onToolError
  , onRetrieverError
  , llmRunWithTokenEvent
  , llmRunWithRetryEvent
  , messageDump
  , messageChunkDump
  , errorText
  ) where

import Control.Exception
  ( Exception (..)
  , SomeException (..)
  , displayException
  , throwIO
  )
import Control.Monad (void)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Typeable (typeOf)
import qualified Data.Vector as Vector
import LangChain.Core.Callbacks.Base
  ( EventMeta (..)
  , LlmResponse (..)
  , RetryState (..)
  , RunId (..)
  )
import LangChain.Core.Load.Dump (dumpd)
import LangChain.Core.Messages
  ( Message (..)
  , MessageChunk (..)
  , messageToolCalls
  )
import LangChain.Core.Tracers.Schemas
  ( Run (..)
  , RunEvent (..)
  , RunType (..)
  , runTypeName
  )

-- | The state shared by the run builders.
--
-- The core owns the live run map, the order map of every traced run and the
-- refcount of the externally injected parents. The run map holds only the runs
-- that have not ended; the order map is kept after a run ends so that a late
-- child can still find its parent's trace identifier and dotted order.
data TracerCore = TracerCore
  { coreRuns :: !(IORef (Map RunId Run))
  -- ^ The live runs, keyed by their identifier.
  , coreOrders :: !(IORef (Map RunId (RunId, Text)))
  -- ^ The trace identifier and dotted order of every run, keyed by identifier.
  , coreExternal :: !(IORef (Map RunId Int))
  -- ^ The number of live children of every externally injected parent.
  }

-- | Build a core with an empty run map, an empty order map and no external
-- parent.
newTracerCore :: IO TracerCore
newTracerCore =
  TracerCore
    <$> newIORef Map.empty
    <*> newIORef Map.empty
    <*> newIORef Map.empty

-- | Read the live run map of a core.
coreRunMap :: TracerCore -> IO (Map RunId Run)
coreRunMap = readIORef . coreRuns

-- | Read the order map of a core.
coreOrderMap :: TracerCore -> IO (Map RunId (RunId, Text))
coreOrderMap = readIORef . coreOrders

-- | Read the refcount map of the externally injected parents.
coreExternalRunIds :: TracerCore -> IO (Map RunId Int)
coreExternalRunIds = readIORef . coreExternal

-- | A refusal of the run builder.
--
-- The first constructor is raised when an event names a run that is not in the
-- run map; the second when the live run has another type than the event
-- expects.
data TracerError
  = -- | The run map has no run with this identifier.
    NoIndexedRun !RunId
  | -- | The run has a type the event does not expect.
    UnexpectedRunType !RunId !RunType !(Set RunType)
  deriving stock (Eq, Show)

-- | The text of a refusal.
--
-- The two messages follow @get_run@ of @tracers/core.py@; the expected types
-- are written as the Python set of their run type names.
tracerErrorMessage :: TracerError -> Text
tracerErrorMessage = \case
  NoIndexedRun identifier ->
    "No indexed run ID " <> unRunId identifier <> "."
  UnexpectedRunType identifier actual expected ->
    "Found "
      <> runTypeName actual
      <> " run at ID "
      <> unRunId identifier
      <> ", but expected "
      <> expectedTypes expected
      <> " run."
  where
    expectedTypes types =
      "{"
        <> Text.intercalate
          ", "
          ["'" <> runTypeName kind <> "'" | kind <- Set.toAscList types]
        <> "}"

-- | A refusal can abort a traced call.
instance Exception TracerError

-- | Look up a live run, optionally refusing a run of an unexpected type.
--
-- A missing identifier raises 'NoIndexedRun'; a live run whose type is not in
-- the expected set raises 'UnexpectedRunType'. 'Nothing' accepts every type.
getRun :: TracerCore -> RunId -> Maybe (Set RunType) -> IO Run
getRun core identifier expected = do
  runs <- readIORef (coreRuns core)
  case Map.lookup identifier runs of
    Nothing -> throwIO (NoIndexedRun identifier)
    Just run -> case expected of
      Just kinds
        | not (Set.member (runType run) kinds) ->
            throwIO (UnexpectedRunType identifier (runType run) kinds)
      _ -> pure run

-- | Attach a run to the trace tree and put it in the run map.
--
-- A run with no parent, or with a parent that is neither in the run map nor in
-- the order map, becomes a root: its parent is cleared, its trace identifier is
-- its own identifier and its dotted order is its own start-time token. A run
-- whose parent is in the order map inherits the parent's trace identifier and
-- appends its own token to the parent's dotted order; when the parent is also
-- live the run is appended to the parent's child list. The order entry is kept
-- so that a later child still finds a completed parent.
startTrace :: TracerCore -> Run -> IO Run
startTrace core run = do
  runs <- readIORef (coreRuns core)
  orders <- readIORef (coreOrders core)
  external <- readIORef (coreExternal core)
  let token = dottedToken run
      parent = runParentId run
      (parentId, traceId, dotted, runsWithParent, external') =
        case parent of
          Nothing -> (Nothing, runId run, token, runs, external)
          Just parentRunId ->
            case Map.lookup parentRunId orders of
              Nothing -> (Nothing, runId run, token, runs, external)
              Just (parentTraceId, parentDotted) ->
                let childDotted = parentDotted <> "." <> token
                    runs' = case Map.lookup parentRunId runs of
                      Nothing -> runs
                      Just parentRun ->
                        Map.insert
                          parentRunId
                          parentRun {runChildRuns = runChildRuns parentRun <> [run]}
                          runs
                    incrementedExternal =
                      if Map.member parentRunId runs
                        then external
                        else Map.insertWith (+) parentRunId 1 external
                 in (Just parentRunId, parentTraceId, childDotted, runs', incrementedExternal)
      attachedRun =
        run
          { runParentId = parentId
          , runTraceId = traceId
          , runDottedOrder = Just dotted
          }
      -- The parent's child list must hold the attached run, not the copy that
      -- still has its provisional identifiers.
      runsWithChild
        | Just parentRunId <- parentId
        , Just parentRun <- Map.lookup parentRunId runsWithParent =
            Map.insert
              parentRunId
              parentRun
                { runChildRuns =
                    filter ((/= runId attachedRun) . runId) (runChildRuns parentRun)
                      <> [attachedRun]
                }
              runsWithParent
        | otherwise = runsWithParent
      withRun = Map.insert (runId attachedRun) attachedRun runsWithChild
      -- Every ancestor holds a copy of its children, so the fresh copies must
      -- be threaded back through the whole live tree to expose the new run to
      -- a nested traversal.
      refreshed = refreshChildren withRun
  writeIORef (coreOrders core) (Map.insert (runId attachedRun) (traceId, dotted) orders)
  writeIORef (coreRuns core) refreshed
  writeIORef (coreExternal core) external'
  pure attachedRun

-- | Thread the fresh run copies through the live tree.
--
-- A parent record embeds a copy of each child run, so updating a run in the map
-- is not enough: every ancestor must point at the fresh copy for a nested
-- traversal to see the new child. The copy currently reachable from any map
-- entry is rebuilt from the map, with the visited identifiers guarding a cycle.
refreshChildren :: Map RunId Run -> Map RunId Run
refreshChildren runs = Map.map (refreshRun Set.empty) runs
  where
    refreshRun seen run
      | Set.member (runId run) seen = run
      | otherwise =
          run
            { runChildRuns =
                map
                  (refreshChild (Set.insert (runId run) seen))
                  (runChildRuns run)
            }
    refreshChild seen child =
      case Map.lookup (runId child) runs of
        Just fresh -> refreshRun seen fresh
        Nothing -> child

-- | Remove a run from the run map and release its external parent.
--
-- The order map is kept, so the completed tree keeps its trace identifiers. An
-- externally injected parent is released from both maps when its last counted
-- live child ends.
endTrace :: TracerCore -> Run -> IO Run
endTrace core run = do
  runs <- readIORef (coreRuns core)
  external <- readIORef (coreExternal core)
  let identifier = runId run
      liveRun = fromMaybe run (Map.lookup identifier runs)
      withoutRun = Map.delete identifier runs
      (external', withoutParent) = case runParentId run of
        Just parentId ->
          case Map.lookup parentId external of
            Just count
              | count <= 1 ->
                  (Map.delete parentId external, Map.delete parentId withoutRun)
            _ -> (external, withoutRun)
        Nothing -> (external, withoutRun)
  writeIORef (coreRuns core) withoutParent
  writeIORef (coreExternal core) external'
  pure liveRun

-- | Create an LLM run from the serialized model and its prompt strings.
--
-- The run type is 'RunTypeLlm', the inputs are @{\"prompts\": prompts}@ and the
-- run carries the event's tags and metadata, its parent and a single @start@
-- event.
createLlmRun :: TracerCore -> EventMeta -> Value -> [Text] -> IO Run
createLlmRun _core meta serialized prompts = do
  now <- getCurrentTime
  pure
    (baseRun meta RunTypeLlm (runNameFromSerialized serialized) now (object ["prompts" .= prompts]))
      { runSerialized = Just serialized
      }

-- | Create a chain run from the serialized chain and its inputs.
--
-- The run type is the event's run type or 'RunTypeChain', an object input is
-- kept unchanged and any other input is wrapped as @{\"input\": value}@.
createChainRun :: TracerCore -> EventMeta -> Maybe RunType -> Value -> Value -> IO Run
createChainRun _core meta runType serialized inputs = do
  now <- getCurrentTime
  pure
    ( baseRun
        meta
        (fromMaybe RunTypeChain runType)
        (runNameFromSerialized serialized)
        now
        (chainValue inputs)
    )
      { runSerialized = Just serialized
      }

-- | Create a tool run from the serialized tool, its input string and its
-- optional structured input.
--
-- A structured object wins over the input string; any other input becomes
-- @{\"input\": inputString}@.
createToolRun :: TracerCore -> EventMeta -> Value -> Text -> Maybe Value -> IO Run
createToolRun _core meta serialized inputString structuredInput = do
  now <- getCurrentTime
  pure
    ( baseRun
        meta
        RunTypeTool
        (runNameFromSerialized serialized)
        now
        (toolValue inputString structuredInput)
    )
      { runSerialized = Just serialized
      }

-- | Create a retriever run from the serialized retriever and its query.
--
-- The run type is 'RunTypeRetriever', the name is the Python fallback
-- @Retriever@ and the inputs are @{\"query\": query}@.
createRetrievalRun :: TracerCore -> EventMeta -> Value -> Text -> IO Run
createRetrievalRun _core meta serialized query = do
  now <- getCurrentTime
  pure
    (baseRun meta RunTypeRetriever "Retriever" now (object ["query" .= query]))
      { runSerialized = Just serialized
      }

-- | Complete an LLM or chat model run with its response.
--
-- The outputs are the raw result with every generation's message serialized;
-- the end time is set and an @end@ event is appended. A tool call count is
-- stored under @tool_call_count@ only when it is greater than zero.
completeLlmRun :: TracerCore -> RunId -> LlmResponse -> IO Run
completeLlmRun core identifier response = do
  run <- getRun core identifier (Just (Set.fromList [RunTypeLlm, RunTypeChatModel]))
  now <- getCurrentTime
  let toolCallCount =
        sum
          [ length (messageToolCalls message)
          | batch <- llmResponseGenerations response
          , message <- batch
          ]
      extra =
        if toolCallCount > 0
          then Map.insert "tool_call_count" (Number (fromIntegral toolCallCount)) (runExtra run)
          else runExtra run
      completed =
        run
          { runEndTime = Just now
          , runOutputs = Just (llmOutputs response)
          , runExtra = extra
          , runEvents = runEvents run <> [RunEvent "end" now Nothing]
          }
  storeRun core completed
  pure completed

-- | Complete a chain run with its outputs.
--
-- An object output is kept unchanged and any other output is wrapped as
-- @{\"output\": value}@. The inputs are replaced when the end event carries
-- them.
completeChainRun :: TracerCore -> RunId -> Value -> Maybe Value -> IO Run
completeChainRun core identifier outputs inputs = do
  run <- getRun core identifier Nothing
  now <- getCurrentTime
  let completed =
        run
          { runEndTime = Just now
          , runOutputs = Just (chainValue outputs)
          , runInputs = maybe (runInputs run) chainValue inputs
          , runEvents = runEvents run <> [RunEvent "end" now Nothing]
          }
  storeRun core completed
  pure completed

-- | Complete a tool run with its output.
--
-- The outputs are @{\"output\": value}@.
completeToolRun :: TracerCore -> RunId -> Value -> IO Run
completeToolRun core identifier output = do
  run <- getRun core identifier (Just (Set.singleton RunTypeTool))
  now <- getCurrentTime
  let completed =
        run
          { runEndTime = Just now
          , runOutputs = Just (object ["output" .= output])
          , runEvents = runEvents run <> [RunEvent "end" now Nothing]
          }
  storeRun core completed
  pure completed

-- | Complete a retriever run with its documents.
--
-- The outputs are @{\"documents\": documents}@.
completeRetrievalRun :: TracerCore -> RunId -> [Value] -> IO Run
completeRetrievalRun core identifier documents = do
  run <- getRun core identifier (Just (Set.singleton RunTypeRetriever))
  now <- getCurrentTime
  let completed =
        run
          { runEndTime = Just now
          , runOutputs = Just (object ["documents" .= documents])
          , runEvents = runEvents run <> [RunEvent "end" now Nothing]
          }
  storeRun core completed
  pure completed

-- | Fail an LLM or chat model run with the rendered exception.
--
-- The error text is 'displayException', the end time is set and an @error@
-- event is appended after the @start@ event. The outputs stay absent.
erroredLlmRun :: TracerCore -> RunId -> SomeException -> IO Run
erroredLlmRun core identifier failure = do
  run <- getRun core identifier (Just (Set.fromList [RunTypeLlm, RunTypeChatModel]))
  now <- getCurrentTime
  let failed =
        run
          { runError = Just (errorText failure)
          , runEndTime = Just now
          , runEvents = runEvents run <> [RunEvent "error" now Nothing]
          }
  storeRun core failed
  pure failed

-- | Fail a chain run with the rendered exception.
--
-- The inputs are replaced when the error event carries them.
erroredChainRun :: TracerCore -> RunId -> Maybe Value -> SomeException -> IO Run
erroredChainRun core identifier inputs failure = do
  run <- getRun core identifier Nothing
  now <- getCurrentTime
  let failed =
        run
          { runError = Just (errorText failure)
          , runEndTime = Just now
          , runInputs = maybe (runInputs run) chainValue inputs
          , runEvents = runEvents run <> [RunEvent "error" now Nothing]
          }
  storeRun core failed
  pure failed

-- | Fail a tool run with the rendered exception.
erroredToolRun :: TracerCore -> RunId -> SomeException -> IO Run
erroredToolRun core identifier failure = do
  run <- getRun core identifier (Just (Set.singleton RunTypeTool))
  now <- getCurrentTime
  let failed =
        run
          { runError = Just (errorText failure)
          , runEndTime = Just now
          , runEvents = runEvents run <> [RunEvent "error" now Nothing]
          }
  storeRun core failed
  pure failed

-- | Fail a retriever run with the rendered exception.
--
-- The error text is 'displayException', the end time is set and an @error@
-- event is appended after the @start@ event. The outputs stay absent.
erroredRetrievalRun :: TracerCore -> RunId -> SomeException -> IO Run
erroredRetrievalRun core identifier failure = do
  run <- getRun core identifier (Just (Set.singleton RunTypeRetriever))
  now <- getCurrentTime
  let failed =
        run
          { runError = Just (errorText failure)
          , runEndTime = Just now
          , runEvents = runEvents run <> [RunEvent "error" now Nothing]
          }
  storeRun core failed
  pure failed

-- | Finish a stored run: expose its fresh copy to every live ancestor, then
-- remove it from the run map with 'endTrace'.
--
-- The completers and the error paths store the run first, so the copy of the
-- run in the map is the one to embed in its parent's child list.
finishRun :: TracerCore -> Run -> IO Run
finishRun core run = do
  modifyIORef' (coreRuns core) refreshChildren
  runs <- readIORef (coreRuns core)
  endTrace core (fromMaybe run (Map.lookup (runId run) runs))

-- | Fail a run with the rendered exception.
--
-- Every error event renders its failure as 'displayException', sets the run's
-- end time, appends an @error@ event after the @start@ event and hands the
-- updated run back to persist once. The LLM, tool and retriever variants keep
-- their expected run types, and the chain variant replaces its inputs when the
-- error carries them.
onLlmError :: TracerCore -> RunId -> SomeException -> IO ()
onLlmError core identifier failure = void (erroredLlmRun core identifier failure)

-- | Handle a chain error event.
onChainError :: TracerCore -> RunId -> Maybe Value -> SomeException -> IO ()
onChainError core identifier inputs failure = void (erroredChainRun core identifier inputs failure)

-- | Handle a tool error event.
onToolError :: TracerCore -> RunId -> SomeException -> IO ()
onToolError core identifier failure = void (erroredToolRun core identifier failure)

-- | Handle a retriever error event.
onRetrieverError :: TracerCore -> RunId -> SomeException -> IO ()
onRetrieverError core identifier failure = void (erroredRetrievalRun core identifier failure)

-- | Append a @new_token@ event to an LLM or chat model run.
--
-- The payload always holds the token and holds the message chunk when one is
-- given.
llmRunWithTokenEvent :: TracerCore -> RunId -> Text -> Maybe MessageChunk -> IO Run
llmRunWithTokenEvent core identifier token chunk = do
  run <- getRun core identifier (Just (Set.fromList [RunTypeLlm, RunTypeChatModel]))
  now <- getCurrentTime
  let payload =
        object
          ( ["token" .= token]
              <> maybe [] (\value -> ["chunk" .= messageChunkDump value]) chunk
          )
      updated = run {runEvents = runEvents run <> [RunEvent "new_token" now (Just payload)]}
  storeRun core updated
  pure updated

-- | Append a @retry@ event to a live run.
--
-- The payload holds the slept seconds, the attempt number, the outcome and,
-- when the state carries a failure, the failure text and its type.
llmRunWithRetryEvent :: TracerCore -> RunId -> RetryState -> IO Run
llmRunWithRetryEvent core identifier state = do
  run <- getRun core identifier Nothing
  now <- getCurrentTime
  let payload = case retryLastFailure state of
        Nothing ->
          object
            [ "slept" .= retryDelaySeconds state
            , "attempt" .= retryAttempt state
            , "outcome" .= ("success" :: Text)
            ]
        Just failure ->
          object
            [ "slept" .= retryDelaySeconds state
            , "attempt" .= retryAttempt state
            , "outcome" .= ("failed" :: Text)
            , "exception" .= errorText failure
            , "exception_type" .= errorTypeName failure
            ]
      updated = run {runEvents = runEvents run <> [RunEvent "retry" now (Just payload)]}
  storeRun core updated
  pure updated

-- | Build a run with the shared defaults of a start event.
baseRun :: EventMeta -> RunType -> Text -> UTCTime -> Value -> Run
baseRun meta kind name startTime inputs =
  Run
    { runId = eventRunId meta
    , runName = fromMaybe name (eventName meta)
    , runType = kind
    , runStartTime = startTime
    , runEndTime = Nothing
    , runInputs = inputs
    , runOutputs = Nothing
    , runError = Nothing
    , runSerialized = Nothing
    , runTags = eventTags meta
    , runExtra = metadataExtra (eventMetadata meta)
    , runEvents = [RunEvent "start" startTime Nothing]
    , runReferenceExampleId = Nothing
    , runParentId = eventParentRunId meta
    , runTraceId = eventRunId meta
    , runDottedOrder = Nothing
    , runChildRuns = []
    }

-- | Write a completed or updated run back into the live run map.
storeRun :: TracerCore -> Run -> IO ()
storeRun core run =
  modifyIORef' (coreRuns core) (Map.insert (runId run) run)

-- | The extra map that carries the event metadata.
--
-- The metadata is stored under the @metadata@ entry when the event has any,
-- as the Python @_get_run_kwargs@ does.
metadataExtra :: Map Text Value -> Map Text Value
metadataExtra metadata
  | Map.null metadata = Map.empty
  | otherwise =
      Map.singleton
        "metadata"
        (Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- Map.toList metadata]))

-- | The Python name of a run: the serialized @name@, then the last element of
-- the serialized @id@, then @unnamed@.
runNameFromSerialized :: Value -> Text
runNameFromSerialized serialized =
  fromMaybe "unnamed" $ case serialized of
    Object object' ->
      case KeyMap.lookup "name" object' of
        Just (String name) -> Just name
        _ -> lastIdSegment object'
    _ -> Nothing

-- | The last element of a serialized @id@ array, when it is a string.
lastIdSegment :: KeyMap.KeyMap Value -> Maybe Text
lastIdSegment object' =
  case KeyMap.lookup "id" object' of
    Just (Array identifiers)
      | not (Vector.null identifiers) ->
          case Vector.last identifiers of
            String identifier -> Just identifier
            _ -> Nothing
    _ -> Nothing

-- | The dotted-order token of a run: its start time followed by its identifier.
dottedToken :: Run -> Text
dottedToken run =
  Text.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%S%6qZ" (runStartTime run))
    <> unRunId (runId run)

-- | A chain input or output: an object is kept and any other value is wrapped.
chainValue :: Value -> Value
chainValue value@(Object _) = value
chainValue value = object ["input" .= value]

-- | The inputs of a tool: its structured object, or its input string wrapped.
toolValue :: Text -> Maybe Value -> Value
toolValue inputString structuredInput =
  case structuredInput of
    Just value@(Object _) -> value
    _ -> object ["input" .= inputString]

-- | The outputs of an LLM result with each generation message serialized.
llmOutputs :: LlmResponse -> Value
llmOutputs response =
  case llmResponseRaw response of
    Object raw ->
      case KeyMap.lookup "generations" raw of
        Just (Array batches) ->
          Object
            ( KeyMap.insert
                "generations"
                (Array (Vector.imap replaceBatch batches))
                raw
            )
        _ -> llmResponseRaw response
    _ -> llmResponseRaw response
  where
    replaceBatch index batch = case batch of
      Array generations ->
        Array (Vector.imap (replaceGeneration index) generations)
      _ -> batch
    replaceGeneration batchIndex generationIndex generation = case generation of
      Object generationObject ->
        case messageAt batchIndex generationIndex of
          Just message ->
            Object (KeyMap.insert "message" (messageDump message) generationObject)
          Nothing -> generation
      _ -> generation
    messageAt batchIndex generationIndex =
      case drop batchIndex (llmResponseGenerations response) of
        batch : _ ->
          case drop generationIndex batch of
            message : _ -> Just message
            [] -> Nothing
        [] -> Nothing

-- | Write a message as the envelope @dumpd@ produces.
messageDump :: Message -> Value
messageDump = \case
  MessageHuman message -> dumpd message
  MessageSystem message -> dumpd message
  MessageAI message -> dumpd message
  MessageTool message -> dumpd message
  MessageChat message -> dumpd message
  MessageFunction message -> dumpd message
  MessageRemove message -> dumpd message

-- | Write a message chunk as the envelope @dumpd@ produces.
messageChunkDump :: MessageChunk -> Value
messageChunkDump = \case
  HumanChunk chunk -> dumpd chunk
  SystemChunk chunk -> dumpd chunk
  AIChunk chunk -> dumpd chunk
  ToolChunk chunk -> dumpd chunk
  ChatChunk chunk -> dumpd chunk
  FunctionChunk chunk -> dumpd chunk

-- | The rendered text of an exception.
--
-- 'displayException' ends an 'ErrorCall' text with a newline; the trailing
-- newline is dropped so that the recorded text is the bare message.
errorText :: SomeException -> Text
errorText = Text.dropWhileEnd (== '\n') . Text.pack . displayException

-- | The type name of an exception, as the Python class name in a retry event.
errorTypeName :: SomeException -> Text
errorTypeName (SomeException exception) =
  Text.pack (show (typeOf exception))
