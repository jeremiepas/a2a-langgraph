-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The callback layer of the runnable call interface.
--
-- A run is named by a @RunId@. Every 'CallbackEvent' carries an @EventMeta@ with
-- the run identifier, the parent run identifier when there is one, the tags and
-- the metadata. The start of a chain run carries the serialized chain and its
-- inputs, and the other chain events carry the outputs, the failure or the data
-- of the moment they report.
--
-- A @CallbackHandler@ declares the event categories it ignores through
-- @HandlerIgnore@ and says with 'handlerRaiseError' whether its failure reaches
-- the caller. The callback manager keeps its handlers and its inheritable
-- handlers in two lists, so a child run inherits only what the caller marks as
-- inheritable. 'CallbackError' reports a dispatch that lacks a parent run, an
-- extra dispatch argument, or an unimplemented event.
--
-- This is the callback layer the runnable call interface needs: it carries the
-- chain events and the run manager that @withChainRun@ in
-- 'LangChain.Core.Runnables.Base' starts, ends and fails. The wider callback
-- layer (language-model, tool, retriever and agent events) is provided by the
-- callbacks change.
module LangChain.Core.Runnables.Callbacks
  ( -- * Run identifiers and events
    RunId (..)
  , HandlerIgnore (..)
  , defaultHandlerIgnore
  , EventMeta (..)
  , CallbackEvent (..)
  , -- * Handlers and managers
    CallbackHandler (..)
  , noopHandler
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
  , -- * Run managers and the chain run operations
    RunManager (..)
  , StartOptions (..)
  , defaultStartOptions
  , freshRunId
  , onChainStart
  , childManager
  , chainEnd
  , chainError
  ) where

import Control.Exception (Exception, SomeException, catch, fromException, throwIO)
import Control.Monad (forM_)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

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
  { ignoreChain :: !Bool
  -- ^ Ignore the chain events.
  }
  deriving stock (Eq, Show)

-- | The default ignore flags: the chain events are handled.
defaultHandlerIgnore :: HandlerIgnore
defaultHandlerIgnore = HandlerIgnore { ignoreChain = False }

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

-- | One callback event.
--
-- Every constructor carries the @EventMeta@ of its run: the run identifier, the
-- parent run identifier when there is one, the tags and the metadata. The chain
-- start carries the serialized chain and its inputs; the chain end carries the
-- outputs; the chain error carries the failure.
data CallbackEvent
  = -- | The start of a chain run with the serialized chain and its inputs.
    EvChainStart EventMeta Value Value
  | -- | The end of a chain run with its outputs.
    EvChainEnd EventMeta Value
  | -- | The failure of a chain run.
    EvChainError EventMeta SomeException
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

-- | A handler that accepts every event without acting.
noopHandler :: Text -> CallbackHandler
noopHandler name =
  CallbackHandler
    { handlerName = name
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \_ -> return ()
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
-- appended, so adding @["a", "b"]@ and then @["a", "c"]@ gives @["b", "a", "c"]@.
-- The inheritable list follows when inheritance is asked.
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

-- | The options of a start event.
--
-- The optional run identifier is used for the first run; the other runs of a
-- batch receive a fresh identifier. The invocation parameters, the call options
-- and the batch size are reported to the handler.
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

-- | One run manager of a run.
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
-- Identifiers are a monotonic counter; the specification only requires them to
-- be unique.
freshRunId :: IO RunId
freshRunId = do
  number <- atomicModifyIORef' runCounter (\current -> (current + 1, current + 1))
  pure (RunId (Text.pack (show number)))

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
    , managerTags = case extraTag of
        Nothing -> runManagerInheritableTags run
        Just tag -> runManagerInheritableTags run <> [tag]
    , managerInheritableTags = runManagerInheritableTags run
    , managerMetadata = runManagerInheritableMetadata run
    , managerInheritableMetadata = runManagerInheritableMetadata run
    , managerLog = runManagerLog run
    }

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
    (EvChainStart (runMeta runManager) serialized inputs)
  pure runManager

-- | Open one run of a start event that returns a single run manager.
startRunManager :: CallbackManager -> StartOptions -> IO RunManager
startRunManager manager options = do
  identifier <- case startRunId options of
    Just given -> pure given
    Nothing -> freshRunId
  pure (runManagerFor manager identifier)

-- | Report the end of a chain run with its outputs.
chainEnd :: RunManager -> Value -> IO ()
chainEnd manager outputs =
  dispatchRunEvent manager (EvChainEnd (runMeta manager) outputs)

-- | Report the failure of a chain run.
chainError :: RunManager -> SomeException -> IO ()
chainError manager failure =
  dispatchRunEvent manager (EvChainError (runMeta manager) failure)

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
-- A handler that opts out of the event is skipped. Any failure is logged, or
-- rethrown when the handler asks for it, and the remaining handlers still
-- receive the event.
dispatchEvent :: (Text -> IO ()) -> [CallbackHandler] -> CallbackEvent -> IO ()
dispatchEvent logSink handlers event =
  forM_ handlers $ \handler ->
    if ignores (handlerIgnore handler) event
      then pure ()
      else handlerOn handler event `catch` handleFailure event handler
  where
    handleFailure _ handler failure
      | isNotImplemented failure = report handler failure
      | handlerRaiseError handler = throwIO failure
      | otherwise = report handler failure

    report handler failure =
      logSink (handlerName handler <> ": " <> Text.pack (show failure))

-- | Whether a handler opts out of an event.
ignores :: HandlerIgnore -> CallbackEvent -> Bool
ignores ignore (EvChainStart {}) = ignoreChain ignore
ignores ignore (EvChainEnd {}) = ignoreChain ignore
ignores ignore (EvChainError {}) = ignoreChain ignore

-- | Whether a failure is the unimplemented-event marker.
isNotImplemented :: SomeException -> Bool
isNotImplemented failure = case fromException failure of
  Just (EventNotImplemented _) -> True
  _ -> False
