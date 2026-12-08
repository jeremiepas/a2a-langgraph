-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The vocabulary of the callback layer.
--
-- A run is named by a 'RunId'. Every 'CallbackEvent' carries an 'EventMeta'
-- with the run identifier, the parent run identifier when there is one, the
-- tags and the metadata. A start event carries the payload of its run, such as
-- the serialized model and the message batches of a chat model start, and the
-- other events carry the outputs, the failures or the data of the moment they
-- report.
--
-- A 'CallbackHandler' declares the event categories it ignores through
-- 'HandlerIgnore' and says with 'handlerRaiseError' whether its failure reaches
-- the caller. The callback manager keeps its handlers and its inheritable
-- handlers in two lists, so a child run inherits only what the caller marks as
-- inheritable. 'CallbackError' reports a dispatch that lacks a parent run, an
-- extra dispatch argument, an unimplemented event, a closed file or a missing
-- colour.
module LangChain.Core.Callbacks.Base
  ( RunId (..)
  , HandlerIgnore (..)
  , defaultHandlerIgnore
  , RetryState (..)
  , EventMeta (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , noopHandler
  , LlmResponse (..)
  , CallbackSpec (..)
  , CallbackManager (..)
  , emptyManager
  , addHandler
  , CallbackError (..)
  ) where

import Control.Exception (Exception, SomeException, throwIO)
import Data.Aeson (Value (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages (Message, MessageChunk)
import System.IO (hPutStrLn, stderr)

-- | The identifier of one run.
--
-- The Python callbacks use a UUID; the port keeps the text form so a caller can
-- supply an identifier without importing the UUID package.
newtype RunId = RunId
  { unRunId :: Text
  -- ^ The text of the identifier.
  }
  deriving stock (Eq, Ord, Show)

-- | The event categories a handler opts out of.
data HandlerIgnore = HandlerIgnore
  { ignoreLlm :: !Bool
  -- ^ Ignore the plain language-model events.
  , ignoreChatModel :: !Bool
  -- ^ Ignore the chat-model start event.
  , ignoreChain :: !Bool
  -- ^ Ignore the chain events.
  , ignoreAgent :: !Bool
  -- ^ Ignore the agent events.
  , ignoreRetriever :: !Bool
  -- ^ Ignore the retriever events.
  , ignoreRetry :: !Bool
  -- ^ Ignore the retry event.
  , ignoreCustomEvent :: !Bool
  -- ^ Ignore the custom event.
  }
  deriving stock (Eq, Show)

-- | The default ignore flags: every category is handled.
defaultHandlerIgnore :: HandlerIgnore
defaultHandlerIgnore =
  HandlerIgnore
    { ignoreLlm = False
    , ignoreChatModel = False
    , ignoreChain = False
    , ignoreAgent = False
    , ignoreRetriever = False
    , ignoreRetry = False
    , ignoreCustomEvent = False
    }

-- | The state of a retried attempt: its number, the failure that caused the
-- retry and the delay before the next attempt.
data RetryState = RetryState
  { retryAttempt :: !Int
  -- ^ The number of the attempt that failed, counted from one.
  , retryLastFailure :: !(Maybe SomeException)
  -- ^ The failure of that attempt, when there is one.
  , retryDelaySeconds :: !Double
  -- ^ The delay in seconds before the next attempt.
  }
  deriving stock (Show)

-- | The identifiers, tags and metadata every event carries.
data EventMeta = EventMeta
  { eventRunId :: !RunId
  -- ^ The identifier of the run that raised the event.
  , eventParentRunId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , eventTags :: ![Text]
  -- ^ The tags of the run.
  , eventMetadata :: !(Map Text Value)
  -- ^ The metadata of the run.
  }
  deriving stock (Eq, Show)

-- | The response an end event carries.
--
-- The generation list has one entry per prompt and each entry holds the
-- messages of that prompt. The provider output is kept as JSON; the raw value
-- is the JSON form of the Python @LLMResult@.
data LlmResponse = LlmResponse
  { llmResponseGenerations :: ![[Message]]
  -- ^ One list of candidate messages per prompt.
  , llmResponseLlmOutput :: !(Maybe Value)
  -- ^ The provider output, if any.
  , llmResponseRaw :: !Value
  -- ^ The JSON form of the result.
  }
  deriving stock (Eq, Show)

-- | One callback event.
--
-- Every constructor carries the 'EventMeta' of its run: the run identifier, the
-- parent run identifier when there is one, the tags and the metadata. The
-- chat-model start carries the serialized model, the messages of every prompt,
-- the prompt strings, the invocation parameters, the call options and the batch
-- size. The error events carry the failure and, for a language-model run, the
-- response received so far when there is one. The two agent events carry their
-- payload as JSON until the typed agent records arrive.
data CallbackEvent
  = -- | The start of a plain language-model run.
    EvLlmStart EventMeta Value [Text]
  | -- | The start of a chat-model run.
    EvChatModelStart
      EventMeta
      Value
      [[Message]]
      [[Text]]
      (Map Text Value)
      (Map Text Value)
      Int
  | -- | One streamed token of a language-model run.
    EvLlmNewToken EventMeta Text (Maybe MessageChunk)
  | -- | The end of a language-model run with its response.
    EvLlmEnd EventMeta LlmResponse
  | -- | The failure of a language-model run with the response so far.
    EvLlmError EventMeta SomeException (Maybe LlmResponse)
  | -- | The start of a chain run with the serialized chain and its inputs.
    EvChainStart EventMeta Value Value
  | -- | The end of a chain run with its outputs.
    EvChainEnd EventMeta Value
  | -- | The failure of a chain run.
    EvChainError EventMeta SomeException
  | -- | The start of a tool run with the serialized tool, the input text and
    -- the input data.
    EvToolStart EventMeta Value Text (Maybe Value)
  | -- | The end of a tool run with its output.
    EvToolEnd EventMeta Value
  | -- | The failure of a tool run.
    EvToolError EventMeta SomeException
  | -- | The start of a retriever run with the serialized retriever and the
    -- query.
    EvRetrieverStart EventMeta Value Text
  | -- | The end of a retriever run with its documents as JSON values.
    EvRetrieverEnd EventMeta [Value]
  | -- | The failure of a retriever run.
    EvRetrieverError EventMeta SomeException
  | -- | A retry with its attempt number, last failure and delay.
    EvRetry EventMeta RetryState
  | -- | Arbitrary text emitted by a run.
    EvText EventMeta Text
  | -- | An agent action.
    EvAgentAction EventMeta Value
  | -- | An agent finish.
    EvAgentFinish EventMeta Value
  | -- | A custom event with its name and its free-form data.
    EvCustom EventMeta Text Value
  deriving stock (Show)

-- | One callback handler.
data CallbackHandler = CallbackHandler
  { handlerName :: !Text
  -- ^ The name of the handler, used in log messages.
  , handlerIgnore :: !HandlerIgnore
  -- ^ The event categories the handler opts out of.
  , handlerRaiseError :: !Bool
  -- ^ Whether a failure of the handler is rethrown instead of logged.
  , handlerOn :: CallbackEvent -> IO ()
  -- ^ The function called for every event the handler accepts.
  }

-- | A handler that ignores every event and reports an unimplemented chat-model
-- start.
noopHandler :: Text -> CallbackHandler
noopHandler name =
  CallbackHandler
    { handlerName = name
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \case
        EvChatModelStart {} -> throwIO (EventNotImplemented name)
        _ -> pure ()
    }

-- | Where the handlers of a call come from.
data CallbackSpec
  = NoCallbacks
  -- ^ The call has no handler.
  | HandlerList [CallbackHandler]
  -- ^ The call carries a plain handler list.
  | ManagerCallbacks CallbackManager
  -- ^ The call carries a configured manager.

-- | A configured callback manager.
data CallbackManager = CallbackManager
  { managerHandlers :: ![CallbackHandler]
  -- ^ The handlers of the manager.
  , managerInheritableHandlers :: ![CallbackHandler]
  -- ^ The handlers inherited by a child run.
  , managerParentRunId :: !(Maybe RunId)
  -- ^ The identifier of the run that owns the manager.
  , managerTags :: ![Text]
  -- ^ The tags of the manager.
  , managerInheritableTags :: ![Text]
  -- ^ The tags inherited by a child run.
  , managerMetadata :: !(Map Text Value)
  -- ^ The metadata of the manager.
  , managerInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata inherited by a child run.
  , managerLog :: Text -> IO ()
  -- ^ The sink for a handler failure.
  }

-- | An empty manager whose log writes one line to standard error.
emptyManager :: CallbackManager
emptyManager =
  CallbackManager
    { managerHandlers = []
    , managerInheritableHandlers = []
    , managerParentRunId = Nothing
    , managerTags = []
    , managerInheritableTags = []
    , managerMetadata = Map.empty
    , managerInheritableMetadata = Map.empty
    , managerLog = hPutStrLn stderr . Text.unpack
    }

-- | Add one handler to a manager.
--
-- An inheritable handler is also added to the inherited list.
addHandler :: Bool -> CallbackHandler -> CallbackManager -> CallbackManager
addHandler inherit handler manager =
  manager
    { managerHandlers = managerHandlers manager <> [handler]
    , managerInheritableHandlers =
        if inherit
          then managerInheritableHandlers manager <> [handler]
          else managerInheritableHandlers manager
    }

-- | A failure of the callbacks layer.
data CallbackError
  = -- | The handler does not implement the event.
    EventNotImplemented Text
  | -- | A dispatch needed a parent run identifier.
    NoParentRun
  | -- | A dispatch received an unexpected extra argument.
    ExtraDispatchArgument
  | -- | A file-backed handler was used after its handle was closed.
    FileNotOpen
  | -- | No colour is available for the console handler.
    NoColorAvailable
  deriving stock (Eq, Show)

-- | A callbacks failure can abort a call.
instance Exception CallbackError
