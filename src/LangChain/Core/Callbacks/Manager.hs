-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The callback manager, the run managers and the event dispatchers.
--
-- A 'CallbackManager' holds the handlers of a run and the inheritable handlers
-- a child run receives, next to the parent run identifier, the tags and
-- metadata and their inheritable counterparts. The operations keep the two
-- handler lists apart, move a repeated tag to the end and merge metadata per
-- key with the nested @lc_versions@ map one level deeper.
--
-- Every start dispatcher returns the 'RunManager' that reports the end or the
-- error of the run and generates a run identifier when the caller gives none.
-- 'childManager' takes only the inheritable handlers, tags and metadata and
-- sets the parent run identifier to the run's identifier; the extra tag of a
-- child is not inherited further. The event reporters honour the ignore flags
-- of a handler, and a handler failure is logged and skipped unless the handler
-- asks for it to be raised. A chat model start that a handler does not
-- implement falls back to the LLM start with the prompt strings of its
-- batches.
module LangChain.Core.Callbacks.Manager
  ( ConfigureOptions (..)
  , configureManager
  , StartOptions (..)
  , defaultStartOptions
  , RunManager (..)
  , freshRunId
  , childManager
  , onLlmStart
  , onChatModelStart
  , onChainStart
  , onToolStart
  , onRetrieverStart
  , onCustomEvent
  , onCustomEventWith
  , GroupOptions (..)
  , ChainGroup (..)
  , withChainGroup
  , llmNewToken
  , llmEnd
  , llmError
  , chainEnd
  , chainError
  , agentAction
  , agentFinish
  , toolEnd
  , toolError
  , toolErrorWith
  , retrieverEnd
  , retrieverError
  , sendText
  , retryEvent
  ) where

import Control.Exception (SomeException, catch, fromException, mask, throwIO, try)
import Control.Monad (forM, forM_, replicateM, unless)
import Data.Aeson (Value, object, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , HandlerIgnore (..)
  , LlmResponse
  , RetryState
  , RunId (..)
  , addHandler
  , addMetadata
  , addTags
  , copyManager
  , emptyManager
  )
import LangChain.Core.Messages (Message, MessageChunk)
import LangChain.Core.Utils.Uuid (uuid7)

-- | The inheritable and local values a manager is configured from.
--
-- The inheritable callbacks become both the handlers and the inheritable
-- handlers of the new manager, while the local callbacks become handlers only.
-- The inheritable tags and metadata are inheritable and the local ones are
-- not.
data ConfigureOptions = ConfigureOptions
  { configureInheritableCallbacks :: !CallbackSpec
  -- ^ The callbacks a child run inherits.
  , configureLocalCallbacks :: !CallbackSpec
  -- ^ The callbacks local to this run.
  , configureInheritableTags :: ![Text]
  -- ^ The tags a child run inherits.
  , configureLocalTags :: ![Text]
  -- ^ The tags local to this run.
  , configureInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata a child run inherits.
  , configureLocalMetadata :: !(Map Text Value)
  -- ^ The metadata local to this run.
  }

-- | Build a callback manager from its inheritable and local values.
--
-- A list of inheritable callbacks is copied into both handler lists, so a
-- change to the caller's list leaves the manager unchanged. When the
-- inheritable callbacks are already a manager, its handlers, inheritable
-- handlers, tags, metadata and parent run identifier are copied and the local
-- values are added on top. This follows @_configure@ in the Python manager.
configureManager :: ConfigureOptions -> CallbackManager
configureManager options =
  addMetadata
    False
    (configureLocalMetadata options)
    ( addMetadata
        True
        (configureInheritableMetadata options)
        ( addTags
            False
            (configureLocalTags options)
            ( addTags
                True
                (configureInheritableTags options)
                (foldl addLocalHandler base localHandlers)
            )
        )
    )
  where
    base = case configureInheritableCallbacks options of
      NoCallbacks -> emptyManager
      HandlerList handlers ->
        emptyManager
          { managerHandlers = handlers
          , managerInheritableHandlers = handlers
          }
      ManagerCallbacks manager -> copyManager manager
    localHandlers = case configureLocalCallbacks options of
      NoCallbacks -> []
      HandlerList handlers -> handlers
      ManagerCallbacks manager -> managerHandlers manager
    addLocalHandler manager handler = addHandler False handler manager

-- | The options of a start event.
--
-- The optional run identifier is used for the first run; the other runs of a
-- batch receive a fresh identifier. The invocation parameters, the call
-- options and the batch size are reported to the handler. The run name, the
-- chain run type and the tool-call identifier travel in the 'EventMeta' of the
-- start event.
data StartOptions = StartOptions
  { startRunId :: !(Maybe RunId)
  -- ^ The identifier of the first run, when the caller supplied one.
  , startInvocationParams :: !(Map Text Value)
  -- ^ The invocation parameters of the call.
  , startOptions :: !(Map Text Value)
  -- ^ The options of the call.
  , startBatchSize :: !Int
  -- ^ The number of prompts the start event covers.
  , startRunName :: !(Maybe Text)
  -- ^ The name of the run, which wins over the name of the serialized form.
  , startRunType :: !(Maybe Text)
  -- ^ The run type of a chain start when it is not @chain@.
  , startToolCallId :: !(Maybe Text)
  -- ^ The tool-call identifier of a tool start.
  }
  deriving stock (Eq, Show)

-- | The default start options: no run identifier, no parameters, no options
-- and a batch size of one.
defaultStartOptions :: StartOptions
defaultStartOptions =
  StartOptions
    { startRunId = Nothing
    , startInvocationParams = mempty
    , startOptions = mempty
    , startBatchSize = 1
    , startRunName = Nothing
    , startRunType = Nothing
    , startToolCallId = Nothing
    }

-- | One run manager of a model call.
--
-- A run manager carries the identifier of its run, its parent identifier, the
-- handlers, the tags and the metadata, and the log sink for handler failures.
data RunManager = RunManager
  { runManagerId :: !RunId
  -- ^ The identifier of the run.
  , runManagerParentId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , runManagerHandlers :: ![CallbackHandler]
  -- ^ The handlers of the run.
  , runManagerInheritableHandlers :: ![CallbackHandler]
  -- ^ The handlers inherited by a child run.
  , runManagerTags :: ![Text]
  -- ^ The tags of the run.
  , runManagerInheritableTags :: ![Text]
  -- ^ The tags inherited by a child run.
  , runManagerMetadata :: !(Map Text Value)
  -- ^ The metadata of the run.
  , runManagerInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata inherited by a child run.
  , runManagerLog :: Text -> IO ()
  -- ^ The sink for a handler failure.
  }

-- | Generate a fresh run identifier: a time-ordered UUIDv7 from
-- "LangChain.Core.Utils.Uuid", so successive identifiers increase.
freshRunId :: IO RunId
freshRunId = RunId <$> uuid7

-- | The run manager of one run opened by a start dispatcher.
--
-- The run manager copies the parent identifier, the handlers, the tags and the
-- metadata of the manager, next to the identifier of the new run.
runManagerFor :: CallbackManager -> RunId -> RunManager
runManagerFor manager identifier =
  RunManager
    { runManagerId = identifier
    , runManagerParentId = managerParentRunId manager
    , runManagerHandlers = managerHandlers manager
    , runManagerInheritableHandlers = managerInheritableHandlers manager
    , runManagerTags = managerTags manager
    , runManagerInheritableTags = managerInheritableTags manager
    , runManagerMetadata = managerMetadata manager
    , runManagerInheritableMetadata = managerInheritableMetadata manager
    , runManagerLog = managerLog manager
    }

-- | The manager a called run starts from.
--
-- Its parent run identifier is the identifier of the run manager, and it
-- carries only the inheritable handlers, tags and metadata of that run, so the
-- non-inheritable values do not reach the child. The optional extra tag, such
-- as @retry:attempt:2@, is added to the child's tags but not to its inheritable
-- tags, so a grandchild does not inherit it.
childManager :: RunManager -> Maybe Text -> CallbackManager
childManager run extraTag =
  CallbackManager
    { managerHandlers = runManagerInheritableHandlers run
    , managerInheritableHandlers = runManagerInheritableHandlers run
    , managerParentRunId = Just (runManagerId run)
    , managerTags = foldl addExtraTag (runManagerInheritableTags run) extraTag
    , managerInheritableTags = runManagerInheritableTags run
    , managerMetadata = runManagerInheritableMetadata run
    , managerInheritableMetadata = runManagerInheritableMetadata run
    , managerLog = runManagerLog run
    }
  where
    addExtraTag tags tag = tags <> [tag]

-- | Open one run per prompt and report the LLM start event.
--
-- The first run uses the identifier of the start options when it carries one;
-- every other run gets a fresh identifier. Each run receives its own event
-- with the common tags and metadata of the manager.
onLlmStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  [Text] ->
  IO [RunManager]
onLlmStart manager options serialized prompts = do
  identifiers <- promptRunIds (startRunId options) (length prompts)
  forM (zip identifiers prompts) $ \(identifier, prompt) -> do
    let runManager = runManagerFor manager identifier
    dispatchEvent
      (managerLog manager)
      (managerHandlers manager)
      (EvLlmStart (startMeta options runManager) serialized [prompt])
    pure runManager

-- | Open one run per prompt and report the chat-model start event.
--
-- The first run uses the identifier of the start options when it carries one;
-- every other run gets a fresh identifier. Each run receives its own event
-- with the common tags and metadata of the manager.
onChatModelStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  [[Message]] ->
  [[Text]] ->
  IO [RunManager]
onChatModelStart manager options serialized messages prompts = do
  identifiers <- promptRunIds (startRunId options) (length messages)
  forM (zip3 identifiers messages prompts) $ \(identifier, promptMessages, promptTexts) -> do
    let runManager = runManagerFor manager identifier
        -- One event per prompt, each carrying a batch of one, as the Python
        -- @on_chat_model_start@ does with @[message_list]@.
        event =
          EvChatModelStart
            (startMeta options runManager)
            serialized
            [promptMessages]
            [promptTexts]
            (startInvocationParams options)
            (startOptions options)
            (startBatchSize options)
    dispatchEvent (managerLog manager) (managerHandlers manager) event
    pure runManager

-- | Open one chain run and report the chain start event.
--
-- The run uses the identifier of the start options when it carries one and a
-- fresh identifier otherwise.
onChainStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  Value ->
  IO RunManager
onChainStart manager options serialized inputs = do
  runManager <- startRunManager manager options
  dispatchEvent
    (managerLog manager)
    (managerHandlers manager)
    (EvChainStart (startMeta options runManager) serialized inputs)
  pure runManager

-- | Open one tool run and report the tool start event.
--
-- The event carries the serialized tool, the input as text and the input as
-- data.
onToolStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  Text ->
  Maybe Value ->
  IO RunManager
onToolStart manager options serialized inputText inputData = do
  runManager <- startRunManager manager options
  dispatchEvent
    (managerLog manager)
    (managerHandlers manager)
    (EvToolStart (startMeta options runManager) serialized inputText inputData)
  pure runManager

-- | Open one retriever run and report the retriever start event.
--
-- The event carries the serialized retriever and the query.
onRetrieverStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  Text ->
  IO RunManager
onRetrieverStart manager options serialized query = do
  runManager <- startRunManager manager options
  dispatchEvent
    (managerLog manager)
    (managerHandlers manager)
    (EvRetrieverStart (startMeta options runManager) serialized query)
  pure runManager

-- | Dispatch a custom event from inside a run.
--
-- The active run is the parent run identifier of the manager; a manager that
-- carries none fails with 'NoParentRun' and dispatches nothing. The event
-- carries the manager's tags and metadata, which include the inherited ones.
-- The handlers that ignore custom events are skipped by the dispatcher.
onCustomEvent :: CallbackManager -> Text -> Value -> IO ()
onCustomEvent manager name value =
  case managerParentRunId manager of
    Nothing -> throwIO NoParentRun
    Just identifier ->
      dispatchEvent
        (managerLog manager)
        (managerHandlers manager)
        ( EvCustom
            EventMeta
              { eventRunId = identifier
              , eventParentRunId = Nothing
              , eventTags = managerTags manager
              , eventMetadata = managerMetadata manager
              , eventName = Nothing
              , eventRunType = Nothing
              , eventToolCallId = Nothing
              }
            name
            value
        )

-- | Dispatch a custom event from inside a run, refusing extra keyword
-- arguments.
--
-- A keyword argument besides the name, the data and the configuration is
-- refused with 'ExtraDispatchArgument', which tells the caller to put the value
-- in the data. A dispatch without a parent run fails with 'NoParentRun' and
-- dispatches nothing, exactly as 'onCustomEvent' does.
onCustomEventWith ::
  CallbackManager ->
  Text ->
  Value ->
  Map Text Value ->
  IO ()
onCustomEventWith manager name value extra
  | Map.null extra = onCustomEvent manager name value
  | otherwise = throwIO ExtraDispatchArgument

-- | The inputs, tags, metadata and optional identifier of a chain group.
--
-- The inputs are the inputs of the group run, the tags and metadata are
-- inheritable so a child run receives them, and the optional run identifier is
-- used for the group run when the caller supplies one.
data GroupOptions = GroupOptions
  { groupInputs :: !Value
  -- ^ The inputs of the chain group.
  , groupTags :: ![Text]
  -- ^ The inheritable tags of the chain group.
  , groupMetadata :: !(Map Text Value)
  -- ^ The inheritable metadata of the chain group.
  , groupRunId :: !(Maybe RunId)
  -- ^ The identifier of the group run, when the caller supplied one.
  }

-- | A chain group that reports several calls as one chain run.
--
-- 'groupManager' is the manager a call of the body starts from: its parent run
-- identifier is the identifier of the group run. 'groupRun' is the run manager
-- of the group. 'groupEnded' says whether the group has already ended, and
-- 'groupEnd' and 'groupError' end the group explicitly so the automatic end or
-- error of 'withChainGroup' is not dispatched a second time.
data ChainGroup = ChainGroup
  { groupManager :: !CallbackManager
  -- ^ The manager a call of the group body starts from.
  , groupRun :: !RunManager
  -- ^ The run manager of the group run.
  , groupEnded :: IO Bool
  -- ^ Whether the group has already been ended.
  , groupEnd :: Value -> IO ()
  -- ^ End the group with the given outputs.
  , groupError :: SomeException -> IO ()
  -- ^ Fail the group with the given failure.
  }

-- | Report several calls as one chain run.
--
-- Opening the group dispatches a chain start with the name and the inputs of
-- the options and passes a 'ChainGroup' whose child runs have the group run as
-- parent. When the body returns normally and the group was not ended
-- explicitly, a chain end with the empty outputs is dispatched. When the body
-- raises and the group was not ended, a chain error carrying the failure is
-- dispatched and the failure is re-raised. The cleanup is masked so an
-- asynchronous exception does not interrupt the end or error dispatch.
withChainGroup ::
  CallbackManager ->
  Text ->
  GroupOptions ->
  (ChainGroup -> IO a) ->
  IO a
withChainGroup manager name options body = mask $ \restore -> do
  let configured =
        addMetadata
          True
          (groupMetadata options)
          (addTags True (groupTags options) manager)
      startOptions =
        defaultStartOptions {startRunId = groupRunId options}
      serialized = object ["name" .= name]
  run <- onChainStart configured startOptions serialized (groupInputs options)
  endedRef <- newIORef False
  let markEnded = writeIORef endedRef True
      group =
        ChainGroup
          { groupManager = childManager run Nothing
          , groupRun = run
          , groupEnded = readIORef endedRef
          , groupEnd = \outputs -> markEnded >> chainEnd run outputs
          , groupError = \failure -> markEnded >> chainError run failure
          }
  outcome <- try (restore (body group))
  case outcome of
    Right value -> do
      ended <- readIORef endedRef
      unless ended (chainEnd run (object []))
      pure value
    Left failure -> do
      ended <- readIORef endedRef
      unless ended (chainError run failure)
      throwIO (failure :: SomeException)

-- | Open one run of a start event that returns a single run manager.
startRunManager :: CallbackManager -> StartOptions -> IO RunManager
startRunManager manager options = do
  identifier <- case startRunId options of
    Just given -> pure given
    Nothing -> freshRunId
  pure (runManagerFor manager identifier)

-- | The identifiers of the runs of a start event.
promptRunIds :: Maybe RunId -> Int -> IO [RunId]
promptRunIds firstIdentifier count = case count of
  0 -> pure []
  _ -> case firstIdentifier of
    Just identifier -> (identifier :) <$> replicateM (count - 1) freshRunId
    Nothing -> replicateM count freshRunId

-- | Report one streamed token.
llmNewToken :: RunManager -> Text -> Maybe MessageChunk -> IO ()
llmNewToken manager token chunk =
  dispatchRunEvent manager (EvLlmNewToken (runMeta manager) token chunk)

-- | Report the end of a run.
llmEnd :: RunManager -> LlmResponse -> IO ()
llmEnd manager response =
  dispatchRunEvent manager (EvLlmEnd (runMeta manager) response)

-- | Report the failure of a run together with the response received so far.
llmError :: RunManager -> SomeException -> Maybe LlmResponse -> IO ()
llmError manager failure partial =
  dispatchRunEvent manager (EvLlmError (runMeta manager) failure partial)

-- | Report the end of a chain run with its outputs.
chainEnd :: RunManager -> Value -> IO ()
chainEnd manager outputs =
  dispatchRunEvent manager (EvChainEnd (runMeta manager) outputs)

-- | Report the failure of a chain run.
chainError :: RunManager -> SomeException -> IO ()
chainError manager failure =
  dispatchRunEvent manager (EvChainError (runMeta manager) failure)

-- | Report an agent action.
agentAction :: RunManager -> Value -> IO ()
agentAction manager action =
  dispatchRunEvent manager (EvAgentAction (runMeta manager) action)

-- | Report an agent finish.
agentFinish :: RunManager -> Value -> IO ()
agentFinish manager finish =
  dispatchRunEvent manager (EvAgentFinish (runMeta manager) finish)

-- | Report the end of a tool run with its output.
toolEnd :: RunManager -> Value -> IO ()
toolEnd manager output =
  dispatchRunEvent manager (EvToolEnd (runMeta manager) output)

-- | Report the failure of a tool run.
toolError :: RunManager -> SomeException -> IO ()
toolError manager failure =
  dispatchRunEvent manager (EvToolError (runMeta manager) failure)

-- | Report the failure of a tool run with the identifier of the tool call
-- that invoked it, when there is one.
toolErrorWith :: RunManager -> SomeException -> Maybe Text -> IO ()
toolErrorWith manager failure callId =
  dispatchRunEvent
    manager
    (EvToolError (runMeta manager) {eventToolCallId = callId} failure)

-- | Report the end of a retriever run with its documents.
retrieverEnd :: RunManager -> [Value] -> IO ()
retrieverEnd manager documents =
  dispatchRunEvent manager (EvRetrieverEnd (runMeta manager) documents)

-- | Report the failure of a retriever run.
retrieverError :: RunManager -> SomeException -> IO ()
retrieverError manager failure =
  dispatchRunEvent manager (EvRetrieverError (runMeta manager) failure)

-- | Emit arbitrary text from a run.
sendText :: RunManager -> Text -> IO ()
sendText manager text =
  dispatchRunEvent manager (EvText (runMeta manager) text)

-- | Report a retry with its attempt number, last failure and delay.
retryEvent :: RunManager -> RetryState -> IO ()
retryEvent manager state =
  dispatchRunEvent manager (EvRetry (runMeta manager) state)

-- | The event metadata of a run manager.
runMeta :: RunManager -> EventMeta
runMeta manager =
  EventMeta
    { eventRunId = runManagerId manager
    , eventParentRunId = runManagerParentId manager
    , eventTags = runManagerTags manager
    , eventMetadata = runManagerMetadata manager
    , eventName = Nothing
    , eventRunType = Nothing
    , eventToolCallId = Nothing
    }

-- | The event metadata of a start event: the run's metadata with the run
-- name, the chain run type and the tool-call identifier of the options.
startMeta :: StartOptions -> RunManager -> EventMeta
startMeta options manager =
  (runMeta manager)
    { eventName = startRunName options
    , eventRunType = startRunType options
    , eventToolCallId = startToolCallId options
    }

-- | Dispatch one event to the handlers of a run manager.
dispatchRunEvent :: RunManager -> CallbackEvent -> IO ()
dispatchRunEvent manager event =
  dispatchEvent (runManagerLog manager) (runManagerHandlers manager) event

-- | Dispatch one event to a handler list.
--
-- A handler that opts out of the event is skipped. A handler that does not
-- implement the chat-model start receives the equivalent LLM start with the
-- prompt strings of the event instead; an unimplemented other event is logged
-- and skipped. Any other failure is logged, or rethrown when the handler asks
-- for it, and the remaining handlers still receive the event.
dispatchEvent :: (Text -> IO ()) -> [CallbackHandler] -> CallbackEvent -> IO ()
dispatchEvent logSink handlers event =
  forM_ handlers $ \handler ->
    if ignores (handlerIgnore handler) event
      then pure ()
      else handlerOn handler event `catch` handleFailure event handler
  where
    handleFailure currentEvent handler failure
      | isNotImplemented failure =
          case currentEvent of
            EvChatModelStart meta serialized _ prompts _ _ _ -> do
              let fallback = EvLlmStart meta serialized (concat prompts)
              if ignoreLlm (handlerIgnore handler)
                then pure ()
                else handlerOn handler fallback `catch` handleFailure fallback handler
            _ -> report handler failure
      | handlerRaiseError handler = throwIO failure
      | otherwise = report handler failure

    report handler failure =
      logSink (handlerName handler <> ": " <> Text.pack (show failure))

-- | Whether a handler opts out of an event.
ignores :: HandlerIgnore -> CallbackEvent -> Bool
ignores ignore (EvLlmStart {}) = ignoreLlm ignore
ignores ignore (EvChatModelStart {}) = ignoreChatModel ignore
ignores ignore (EvLlmNewToken {}) = ignoreLlm ignore
ignores ignore (EvLlmEnd {}) = ignoreLlm ignore
ignores ignore (EvLlmError {}) = ignoreLlm ignore
ignores ignore (EvChainStart {}) = ignoreChain ignore
ignores ignore (EvChainEnd {}) = ignoreChain ignore
ignores ignore (EvChainError {}) = ignoreChain ignore
ignores _ (EvToolStart {}) = False
ignores _ (EvToolEnd {}) = False
ignores _ (EvToolError {}) = False
ignores ignore (EvRetrieverStart {}) = ignoreRetriever ignore
ignores ignore (EvRetrieverEnd {}) = ignoreRetriever ignore
ignores ignore (EvRetrieverError {}) = ignoreRetriever ignore
ignores ignore (EvRetry {}) = ignoreRetry ignore
ignores _ (EvText {}) = False
ignores ignore (EvAgentAction {}) = ignoreAgent ignore
ignores ignore (EvAgentFinish {}) = ignoreAgent ignore
ignores ignore (EvCustom {}) = ignoreCustomEvent ignore

-- | Whether a failure is the unimplemented-event marker.
isNotImplemented :: SomeException -> Bool
isNotImplemented failure = case fromException failure of
  Just (EventNotImplemented _) -> True
  _ -> False
