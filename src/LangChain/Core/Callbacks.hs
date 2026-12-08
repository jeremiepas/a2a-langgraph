-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The subset of the callback layer a tool run reports to.
--
-- The full callback layer is ported by @a2a-langgraph-core-callbacks-config@.
-- This module keeps the tool layer compilable against that change: it carries
-- the @RunManager@ and the @StartOptions@ of a run and dispatches the tool
-- start, end and error events the tool layer raises. A caller builds a manager
-- from handlers, passes it on the run context and observes one start and one
-- end (or one error) per run.
module LangChain.Core.Callbacks
  ( RunId (..)
  , EventMeta (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackSpec (..)
  , CallbackManager (..)
  , emptyManager
  , addHandler
  , ConfigureOptions (..)
  , defaultConfigureOptions
  , configureManager
  , StartOptions (..)
  , defaultStartOptions
  , RunManager (..)
  , freshRunId
  , onToolStart
  , toolEnd
  , toolError
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, catch)
import Data.Aeson (Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import qualified Data.UUID as Uuid
import qualified Data.UUID.V4 as Uuid
import System.IO (stderr)

-- | The identifier of a run.
newtype RunId = RunId
  { unRunId :: Text
  -- ^ The text form of the identifier.
  }
  deriving stock (Eq, Ord, Show)

-- | The coordinates every callback event carries.
--
-- A handler reads the run identifier, the parent run identifier, the tags and
-- the metadata of the run from here.
data EventMeta = EventMeta
  { eventRunId :: !RunId
  -- ^ The identifier of the run.
  , eventParentRunId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , eventTags :: ![Text]
  -- ^ The tags of the run.
  , eventMetadata :: !(Map Text Value)
  -- ^ The metadata of the run.
  }
  deriving stock (Eq, Show)

-- | The tool events a run raises.
--
-- A start event carries the serialized tool, the input string and the filtered
-- input object; an end event carries the run's output; an error event carries
-- the failure that aborted the run.
data CallbackEvent
  = -- | A tool started before it ran.
    EvToolStart !EventMeta !Value !Text !(Maybe Value)
  | -- | A tool produced its result.
    EvToolEnd !EventMeta !Value
  | -- | A tool run raised an exception.
    EvToolError !EventMeta !SomeException
  deriving stock (Show)

-- | One callback handler.
--
-- A handler carries its name for a failure report and the action that receives
-- every event. A test handler appends the events to an 'Data.IORef.IORef'.
data CallbackHandler = CallbackHandler
  { handlerName :: !Text
  -- ^ The name of the handler, used in a failure report.
  , handlerOn :: !(CallbackEvent -> IO ())
  -- ^ The action called with every event.
  }

-- | The callback setting of a manager configuration.
--
-- A setting is no callbacks, a list of handlers or an existing manager whose
-- handlers and parent run are reused.
data CallbackSpec
  = -- | No callbacks.
    NoCallbacks
  | -- | A list of handlers.
    HandlerList ![CallbackHandler]
  | -- | The handlers of an existing manager.
    ManagerCallbacks !CallbackManager

-- | The manager a run reports to.
--
-- The manager keeps the handlers of the run, the handlers a child run inherits,
-- the parent run identifier, the tags and the metadata, and the sink for a
-- handler failure.
data CallbackManager = CallbackManager
  { managerHandlers :: ![CallbackHandler]
  -- ^ The handlers of the run.
  , managerInheritableHandlers :: ![CallbackHandler]
  -- ^ The handlers a child run inherits.
  , managerParentRunId :: !(Maybe RunId)
  -- ^ The identifier of the parent run, when there is one.
  , managerTags :: ![Text]
  -- ^ The tags of the run.
  , managerInheritableTags :: ![Text]
  -- ^ The tags a child run inherits.
  , managerMetadata :: !(Map Text Value)
  -- ^ The metadata of the run.
  , managerInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata a child run inherits.
  , managerLog :: !(Text -> IO ())
  -- ^ The sink for a handler failure.
  }

-- | A manager without handlers, tags, metadata or parent run.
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
    , managerLog = defaultLog
    }

-- | Add one handler to a manager.
--
-- An inheritable handler joins both the handlers of the run and the handlers a
-- child run inherits; a local handler joins only the handlers of the run.
addHandler :: Bool -> CallbackHandler -> CallbackManager -> CallbackManager
addHandler inheritable handler manager =
  manager
    { managerHandlers = managerHandlers manager <> [handler]
    , managerInheritableHandlers =
        if inheritable
          then managerInheritableHandlers manager <> [handler]
          else managerInheritableHandlers manager
    }

-- | The options of a manager configuration.
--
-- The inheritable callbacks, tags and metadata reach a child run; the local
-- ones belong to the run only.
data ConfigureOptions = ConfigureOptions
  { configureInheritableCallbacks :: !CallbackSpec
  -- ^ The callbacks a child run inherits.
  , configureLocalCallbacks :: !CallbackSpec
  -- ^ The callbacks of the run only.
  , configureInheritableTags :: ![Text]
  -- ^ The tags a child run inherits.
  , configureLocalTags :: ![Text]
  -- ^ The tags of the run only.
  , configureInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata a child run inherits.
  , configureLocalMetadata :: !(Map Text Value)
  -- ^ The metadata of the run only.
  }

-- | The empty manager configuration.
defaultConfigureOptions :: ConfigureOptions
defaultConfigureOptions =
  ConfigureOptions
    { configureInheritableCallbacks = NoCallbacks
    , configureLocalCallbacks = NoCallbacks
    , configureInheritableTags = []
    , configureLocalTags = []
    , configureInheritableMetadata = Map.empty
    , configureLocalMetadata = Map.empty
    }

-- | Build a manager from a configuration.
--
-- The handler list is the inheritable handlers followed by the local handlers;
-- the inherited handlers, tags and metadata stay on their inheritable fields.
-- When a configured callback spec carries a manager, its parent run and log
-- sink are reused.
configureManager :: ConfigureOptions -> CallbackManager
configureManager options =
  CallbackManager
    { managerHandlers = inheritableHandlers <> localHandlers
    , managerInheritableHandlers = inheritableHandlers
    , managerParentRunId = firstManager (managerParentRunId <$> managers)
    , managerTags = configureInheritableTags options <> configureLocalTags options
    , managerInheritableTags = configureInheritableTags options
    , managerMetadata =
        Map.union
          (configureLocalMetadata options)
          (configureInheritableMetadata options)
    , managerInheritableMetadata = configureInheritableMetadata options
    , managerLog = maybe defaultLog managerLog (firstManager (Just <$> managers))
    }
  where
    managers =
      specManagers (configureInheritableCallbacks options)
        <> specManagers (configureLocalCallbacks options)
    inheritableHandlers =
      specHandlers (configureInheritableCallbacks options)
    localHandlers = specHandlers (configureLocalCallbacks options)

-- | The handlers a callback setting contributes.
specHandlers :: CallbackSpec -> [CallbackHandler]
specHandlers = \case
  NoCallbacks -> []
  HandlerList handlers -> handlers
  ManagerCallbacks manager -> managerHandlers manager

-- | The managers a callback setting contributes.
specManagers :: CallbackSpec -> [CallbackManager]
specManagers = \case
  ManagerCallbacks manager -> [manager]
  _ -> []

-- | The first populated value of a list of optional values.
firstManager :: [Maybe a] -> Maybe a
firstManager = foldr (<|>) Nothing

-- | The options of a run start.
--
-- The optional run identifier is used for the run; the other fields carry the
-- invocation parameters, the call options and the batch size a handler may
-- observe.
data StartOptions = StartOptions
  { startRunId :: !(Maybe RunId)
  -- ^ The identifier of the run, when the caller supplied one.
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
    , startInvocationParams = Map.empty
    , startOptions = Map.empty
    , startBatchSize = 1
    }

-- | The run manager a start event hands to the caller.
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
  -- ^ The handlers a child run inherits.
  , runManagerTags :: ![Text]
  -- ^ The tags of the run.
  , runManagerInheritableTags :: ![Text]
  -- ^ The tags a child run inherits.
  , runManagerMetadata :: !(Map Text Value)
  -- ^ The metadata of the run.
  , runManagerInheritableMetadata :: !(Map Text Value)
  -- ^ The metadata a child run inherits.
  , runManagerLog :: !(Text -> IO ())
  -- ^ The sink for a handler failure.
  }

-- | Generate a fresh run identifier.
freshRunId :: IO RunId
freshRunId = RunId . Uuid.toText <$> Uuid.nextRandom

-- | Report the start of a tool run.
--
-- The run identifier comes from the start options when the caller supplied
-- one and is generated otherwise. The event carries the serialized tool, the
-- input string and the filtered input object, and is dispatched to the
-- handlers of the manager.
onToolStart ::
  CallbackManager ->
  StartOptions ->
  Value ->
  Text ->
  Maybe Value ->
  IO RunManager
onToolStart manager options serialized inputText inputs = do
  identifier <- maybe freshRunId pure (startRunId options)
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
  dispatchEvent
    (managerLog manager)
    (managerHandlers manager)
    (EvToolStart meta serialized inputText inputs)
  pure runManager

-- | Report the end of a tool run.
toolEnd :: RunManager -> Value -> IO ()
toolEnd manager output =
  dispatchEvent
    (runManagerLog manager)
    (runManagerHandlers manager)
    (EvToolEnd (runMeta manager) output)

-- | Report the failure of a tool run.
toolError :: RunManager -> SomeException -> IO ()
toolError manager failure =
  dispatchEvent
    (runManagerLog manager)
    (runManagerHandlers manager)
    (EvToolError (runMeta manager) failure)

-- | The event metadata of a run manager.
runMeta :: RunManager -> EventMeta
runMeta manager =
  EventMeta
    { eventRunId = runManagerId manager
    , eventParentRunId = runManagerParentId manager
    , eventTags = runManagerTags manager
    , eventMetadata = runManagerMetadata manager
    }

-- | Dispatch one event to a handler list.
--
-- A handler failure is reported through the log sink and does not stop the
-- other handlers.
dispatchEvent :: (Text -> IO ()) -> [CallbackHandler] -> CallbackEvent -> IO ()
dispatchEvent logSink handlers event = mapM_ dispatch handlers
  where
    dispatch handler =
      handlerOn handler event `catch` handleFailure handler
    handleFailure :: CallbackHandler -> SomeException -> IO ()
    handleFailure handler failure =
      logSink (handlerName handler <> ": " <> Text.pack (show failure))

-- | The default handler-failure sink, one line on standard error.
defaultLog :: Text -> IO ()
defaultLog = TextIO.hPutStrLn stderr
