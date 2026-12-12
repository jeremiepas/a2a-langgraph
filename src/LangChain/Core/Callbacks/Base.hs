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
  , eventMetaFor
  , CallbackEvent (..)
  , CallbackHandler (..)
  , noopHandler
  , LlmResponse (..)
  , CallbackSpec (..)
  , CallbackManager (..)
  , emptyManager
  , addHandler
  , removeHandler
  , setHandlers
  , addTags
  , removeTags
  , addMetadata
  , removeMetadata
  , mergeMetadata
  , copyManager
  , mergeManagers
  , CallbackError (..)
  ) where

import Control.Exception (Exception, SomeException, throwIO)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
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
  , eventName :: !(Maybe Text)
  -- ^ The name the caller gave the run, which wins over the name of the
  -- serialized form. Set on a start event.
  , eventRunType :: !(Maybe Text)
  -- ^ The run type of a chain start when it is not @chain@, such as
  -- @prompt@ or @parser@.
  , eventToolCallId :: !(Maybe Text)
  -- ^ The tool-call identifier of a tool start or a tool error.
  }
  deriving stock (Eq, Show)

-- | The metadata of a run with no parent, tags, metadata, name, run type or
-- tool-call identifier.
eventMetaFor :: RunId -> EventMeta
eventMetaFor identifier =
  EventMeta
    { eventRunId = identifier
    , eventParentRunId = Nothing
    , eventTags = []
    , eventMetadata = Map.empty
    , eventName = Nothing
    , eventRunType = Nothing
    , eventToolCallId = Nothing
    }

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

-- | A handler that accepts every event without acting, except a chat-model
-- start, which it reports as unimplemented.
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
-- A handler whose name is already present is not added twice. An inheritable
-- handler is also added to the inherited list.
addHandler :: Bool -> CallbackHandler -> CallbackManager -> CallbackManager
addHandler inherit handler manager =
  manager
    { managerHandlers = addHandlerToList (managerHandlers manager) handler
    , managerInheritableHandlers =
        if inherit
          then addHandlerToList (managerInheritableHandlers manager) handler
          else managerInheritableHandlers manager
    }

-- | Remove one handler from both of a manager's handler lists.
--
-- The removal succeeds when the handler is in only one of the two lists.
removeHandler :: CallbackHandler -> CallbackManager -> CallbackManager
removeHandler handler manager =
  manager
    { managerHandlers = filter (not . sameHandler handler) (managerHandlers manager)
    , managerInheritableHandlers =
        filter
          (not . sameHandler handler)
          (managerInheritableHandlers manager)
    }

-- | Replace the handlers of a manager with the given list.
--
-- An inheritable list replaces the inherited list; otherwise the inherited list
-- is emptied.
setHandlers :: Bool -> [CallbackHandler] -> CallbackManager -> CallbackManager
setHandlers inherit handlers manager =
  foldl
    (\acc handler -> addHandler inherit handler acc)
    ( manager
        { managerHandlers = []
        , managerInheritableHandlers = []
        }
    )
    handlers

-- | Add tags to a manager.
--
-- A tag that is already present is moved to the end before the new tags are
-- appended, so adding @["a", "b"]@ and then @["a", "c"]@ gives
-- @["b", "a", "c"]@. The inheritable list follows when inheritance is asked.
addTags :: Bool -> [Text] -> CallbackManager -> CallbackManager
addTags inherit tags manager =
  let moved = foldl moveToEnd manager tags
      movedTags = managerTags moved <> tags
      movedInheritable =
        if inherit
          then managerInheritableTags moved <> tags
          else managerInheritableTags moved
   in moved
        { managerTags = movedTags
        , managerInheritableTags = movedInheritable
        }
  where
    moveToEnd acc tag
      | tag `elem` managerTags acc = removeTags [tag] acc
      | otherwise = acc

-- | Remove tags from both tag lists of a manager.
removeTags :: [Text] -> CallbackManager -> CallbackManager
removeTags tags manager =
  manager
    { managerTags = foldl (flip deleteFirst) (managerTags manager) tags
    , managerInheritableTags =
        foldl (flip deleteFirst) (managerInheritableTags manager) tags
    }

-- | Add metadata to a manager, merging it per key.
--
-- The new value wins on a conflict. The nested @lc_versions@ map merges one
-- level deeper so versions of several packages coexist. The inheritable map
-- follows when inheritance is asked.
addMetadata :: Bool -> Map Text Value -> CallbackManager -> CallbackManager
addMetadata inherit metadata manager =
  manager
    { managerMetadata = mergeMetadata (managerMetadata manager) metadata
    , managerInheritableMetadata =
        if inherit
          then
            mergeMetadata
              (managerInheritableMetadata manager)
              metadata
          else managerInheritableMetadata manager
    }

-- | Remove metadata keys from both metadata maps of a manager.
removeMetadata :: [Text] -> CallbackManager -> CallbackManager
removeMetadata keys manager =
  manager
    { managerMetadata = foldr Map.delete (managerMetadata manager) keys
    , managerInheritableMetadata =
        foldr Map.delete (managerInheritableMetadata manager) keys
    }

-- | Copy a manager so a change to the copy leaves the source unchanged.
copyManager :: CallbackManager -> CallbackManager
copyManager manager =
  CallbackManager
    { managerHandlers = managerHandlers manager
    , managerInheritableHandlers = managerInheritableHandlers manager
    , managerParentRunId = managerParentRunId manager
    , managerTags = managerTags manager
    , managerInheritableTags = managerInheritableTags manager
    , managerMetadata = managerMetadata manager
    , managerInheritableMetadata = managerInheritableMetadata manager
    , managerLog = managerLog manager
    }

-- | Merge two managers from left to right.
--
-- The two handler lists are combined each on its own, without duplicates. The
-- parent run identifier of the first manager that has one is kept. Tags are
-- combined without duplicates and metadata merges per key with the later value
-- winning; a nested @lc_versions@ map merges one level deeper.
mergeManagers :: CallbackManager -> CallbackManager -> CallbackManager
mergeManagers left right =
  CallbackManager
    { managerHandlers =
        addHandlerList (managerHandlers left) (managerHandlers right)
    , managerInheritableHandlers =
        addHandlerList
          (managerInheritableHandlers left)
          (managerInheritableHandlers right)
    , managerParentRunId =
        case managerParentRunId left of
          Just runId -> Just runId
          Nothing -> managerParentRunId right
    , managerTags = unique (managerTags left <> managerTags right)
    , managerInheritableTags =
        unique (managerInheritableTags left <> managerInheritableTags right)
    , managerMetadata =
        mergeMetadata (managerMetadata left) (managerMetadata right)
    , managerInheritableMetadata =
        mergeMetadata
          (managerInheritableMetadata left)
          (managerInheritableMetadata right)
    , managerLog = managerLog left
    }

-- | Whether two handlers name the same handler.
--
-- A handler holds a function, so it cannot be compared structurally; the name
-- is its identity in the handler lists, as the tests and the log messages use
-- it.
sameHandler :: CallbackHandler -> CallbackHandler -> Bool
sameHandler left right = handlerName left == handlerName right

-- | Append a handler unless one with the same name is already present.
addHandlerToList :: [CallbackHandler] -> CallbackHandler -> [CallbackHandler]
addHandlerToList handlers handler
  | any (sameHandler handler) handlers = handlers
  | otherwise = handlers <> [handler]

-- | Append every handler that is not already present, keeping the order.
addHandlerList :: [CallbackHandler] -> [CallbackHandler] -> [CallbackHandler]
addHandlerList = foldl addHandlerToList

-- | Remove the first occurrence of a value from a list.
deleteFirst :: Eq a => a -> [a] -> [a]
deleteFirst value = go
  where
    go [] = []
    go (current : rest)
      | current == value = rest
      | otherwise = current : go rest

-- | Drop the later occurrences of a value while keeping the first order.
unique :: Eq a => [a] -> [a]
unique = foldl (\acc value -> if value `elem` acc then acc else acc <> [value]) []

-- | Merge two metadata maps, with the second value winning per key.
--
-- The nested @lc_versions@ map accumulates so versions of several packages
-- coexist; a package present in both maps keeps the incoming version. This
-- follows @_merge_metadata_dicts@.
mergeMetadata :: Map Text Value -> Map Text Value -> Map Text Value
mergeMetadata base incoming =
  case mergedLcVersions of
    Just versions -> Map.insert "lc_versions" versions merged
    Nothing -> merged
  where
    merged = Map.union incoming base
    mergedLcVersions =
      case (Map.lookup "lc_versions" base, Map.lookup "lc_versions" incoming) of
        (Just (Object baseVersions), Just (Object incomingVersions)) ->
          Just (Object (KeyMap.union incomingVersions baseVersions))
        (_, Just (Object incomingVersions)) ->
          Just (Object incomingVersions)
        (Just (Object baseVersions), Nothing) ->
          Just (Object baseVersions)
        _ -> Map.lookup "lc_versions" merged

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
