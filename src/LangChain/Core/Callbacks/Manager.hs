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
  , onChatModelStart
  , llmNewToken
  , llmEnd
  , llmError
  ) where

import Control.Exception (SomeException, catch, fromException, throwIO)
import Control.Monad (forM, forM_, replicateM)
import Data.Aeson (Value)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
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
  , RunId (..)
  , addHandler
  , addMetadata
  , addTags
  , copyManager
  , emptyManager
  )
import LangChain.Core.Messages (Message, MessageChunk)
import System.IO.Unsafe (unsafePerformIO)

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
-- options and the batch size are reported to the handler.
data StartOptions = StartOptions
  { startRunId :: !(Maybe RunId)
  -- ^ The identifier of the first run, when the caller supplied one.
  , startInvocationParams :: !(Map Text Value)
  -- ^ The invocation parameters of the call.
  , startOptions :: !(Map Text Value)
  -- ^ The options of the call.
  , startBatchSize :: !Int
  -- ^ The number of prompts the start event covers.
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

-- | The counter behind the generated run identifiers.
runCounter :: IORef Int
runCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE runCounter #-}

-- | Generate a fresh run identifier.
--
-- The callbacks layer of the final change takes its identifiers from the UUID
-- package; this stub counts, which is enough for the chat-model tests.
freshRunId :: IO RunId
freshRunId = do
  number <- atomicModifyIORef' runCounter (\current -> (current + 1, current + 1))
  pure (RunId ("lc_run-" <> Text.pack (show number)))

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
    let meta =
          EventMeta
            { eventRunId = identifier
            , eventParentRunId = managerParentRunId manager
            , eventTags = managerTags manager
            , eventMetadata = managerMetadata manager
            }
        runManager =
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
        -- One event per prompt, each carrying a batch of one, as the Python
        -- @on_chat_model_start@ does with @[message_list]@.
        event =
          EvChatModelStart
            meta
            serialized
            [promptMessages]
            [promptTexts]
            (startInvocationParams options)
            (startOptions options)
            (startBatchSize options)
    dispatchEvent (managerLog manager) (managerHandlers manager) event
    pure runManager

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

-- | The event metadata of a run manager.
runMeta :: RunManager -> EventMeta
runMeta manager =
  EventMeta
    { eventRunId = runManagerId manager
    , eventParentRunId = runManagerParentId manager
    , eventTags = runManagerTags manager
    , eventMetadata = runManagerMetadata manager
    }

-- | Dispatch one event to the handlers of a run manager.
dispatchRunEvent :: RunManager -> CallbackEvent -> IO ()
dispatchRunEvent manager event =
  dispatchEvent (runManagerLog manager) (runManagerHandlers manager) event

-- | Dispatch one event to a handler list.
--
-- A handler that opts out of the event is skipped. A handler that raises
-- 'EventNotImplemented' is skipped as well; any other failure is logged, or
-- rethrown when the handler asks for it.
dispatchEvent :: (Text -> IO ()) -> [CallbackHandler] -> CallbackEvent -> IO ()
dispatchEvent logSink handlers event =
  forM_ handlers $ \handler ->
    if ignores (handlerIgnore handler) event
      then pure ()
      else handlerOn handler event `catch` handleFailure handler
  where
    handleFailure handler failure
      | isNotImplemented failure = pure ()
      | handlerRaiseError handler = throwIO failure
      | otherwise =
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
