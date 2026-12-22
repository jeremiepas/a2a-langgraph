-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | Subgraph discovery, subgraph handles and lifecycle events.
module LangGraph.Stream.Lifecycle
  ( SubgraphStatus (..)
  , LifecycleCause (..)
  , LifecyclePayload (..)
  , parseNsSegment
  , TasksState (..)
  , newTasksState
  , noteTaskNamespace
  , statusFromException
  , lifecycleTransformer
  , SubgraphRunStream
  , subgraphPath
  , subgraphGraphName
  , subgraphTriggerCallId
  , subgraphStatus
  , subgraphError
  , subgraphExtensions
  , subgraphEvents
  , subgraphMux
  , subgraphTransformer
  ) where

import Control.Exception (SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import LangGraph.Errors (LangGraphError (..))
import LangGraph.Stream.Channel (StreamChannel, channelPush, newChannel)
import LangGraph.Stream.Mux
  ( Projection (..)
  , StreamError (..)
  , StreamMux
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  , muxClose
  , muxFail
  , muxLog
  , muxMakeChild
  , muxProjections
  , muxPush
  )
import LangGraph.Stream.Types (EventData (..), Namespace (..), PartPayload (..), ProtocolEvent (..))
import LangGraph.Types (GraphError (..), StreamMode (..))

-- | The status of a subgraph: the event of a lifecycle payload and the status
-- of a subgraph handle.
data SubgraphStatus
  = -- | The subgraph started and has not ended.
    SubgraphStarted
  | -- | The subgraph ended normally.
    SubgraphCompleted
  | -- | The subgraph ended with an error.
    SubgraphFailed
  | -- | The subgraph was interrupted.
    SubgraphInterrupted
  | -- | The run was drained while the subgraph was open.
    SubgraphDrained
  deriving stock (Eq, Show)

-- | Why a subgraph ran.
newtype LifecycleCause
  = -- | The subgraph was started by the tool call with this identifier.
    CauseToolCall Text
  deriving stock (Eq, Show)

-- | A payload of the @lifecycle@ projection.
data LifecyclePayload = LifecyclePayload
  { lifecycleEvent :: SubgraphStatus
  -- ^ What happened to the subgraph.
  , lifecycleNamespace :: [Text]
  -- ^ The namespace of the subgraph.
  , lifecycleGraphName :: Maybe Text
  -- ^ The graph name: the agent name or the parsed node name.
  , lifecycleTriggerCallId :: Maybe Text
  -- ^ The identifier of the task that triggered the subgraph.
  , lifecycleCause :: Maybe LifecycleCause
  -- ^ Why the subgraph ran, when known.
  , lifecycleError :: Maybe Text
  -- ^ The error text of a failed subgraph.
  }
  deriving stock (Eq, Show)

-- | Split a namespace segment @name:id@ into its node name and its optional
-- task identifier. The split is at the last colon; a segment without a colon,
-- or with nothing after it, has no identifier.
parseNsSegment :: Text -> (Text, Maybe Text)
parseNsSegment seg = case T.breakOnEnd ":" seg of
  ("", _) -> (seg, Nothing)
  (pre, post)
    | T.null post -> (T.dropEnd 1 pre, Nothing)
    | otherwise -> (T.dropEnd 1 pre, Just post)

-- | The bookkeeping shared by the lifecycle and subgraph transformers.
data TasksState = TasksState
  { tsSeen :: IORef (Set [Text])
  -- ^ Namespaces already discovered, with or without a task identifier.
  , tsOpen :: IORef (Map [Text] Text)
  -- ^ Namespaces awaiting a terminal payload, with their trigger task identifier.
  , tsParentIdentity :: IORef (Map [Text] Text)
  -- ^ The agent name recorded for a namespace from its task metadata.
  , tsPendingToolCalls :: IORef (Map Text Text)
  -- ^ Tool-call identifiers still pending, keyed by task identifier.
  }

-- | An empty bookkeeping.
newTasksState :: IO TasksState
newTasksState =
  TasksState <$> newIORef Set.empty <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty

-- | Note a task event at a namespace. The first sight of a namespace marks it
-- seen; when its last segment carries a task identifier it is also opened and
-- a @started@ payload is returned. A repeat, or a namespace without an
-- identifier, returns nothing. The graph name is the given agent name when
-- present and the parsed node name otherwise.
noteTaskNamespace :: TasksState -> Maybe Text -> [Text] -> IO (Maybe LifecyclePayload)
noteTaskNamespace st agent ns
  | null ns = pure Nothing
  | otherwise = do
      fresh <- atomicModifyIORef' (tsSeen st) $ \s ->
        (Set.insert ns s, not (Set.member ns s))
      let (node, trigger) = parseNsSegment (last ns)
      case (fresh, trigger) of
        (True, Just tid) -> do
          atomicModifyIORef' (tsOpen st) (\m -> (Map.insert ns tid m, ()))
          let name = maybe node id agent
          forM_ agent $ \a -> atomicModifyIORef' (tsParentIdentity st) (\m -> (Map.insert ns a m, ()))
          pure
            ( Just
                LifecyclePayload
                  { lifecycleEvent = SubgraphStarted
                  , lifecycleNamespace = ns
                  , lifecycleGraphName = Just name
                  , lifecycleTriggerCallId = Just tid
                  , lifecycleCause = Nothing
                  , lifecycleError = Nothing
                  }
            )
        _ -> pure Nothing

-- | The terminal status of a subgraph for a run error: a graph interrupt is
-- 'SubgraphInterrupted', a drained run is 'SubgraphDrained' with no error text,
-- and any other error is 'SubgraphFailed' with its text. The display newline
-- that 'displayException' appends is dropped so the error text has no trailing
-- whitespace when embedded in structured payloads.
statusFromException :: SomeException -> (SubgraphStatus, Maybe Text)
statusFromException e = case (fromException e, fromException e) of
  (Just (GraphInterrupt _), _) -> (SubgraphInterrupted, Nothing)
  (_, Just (GraphError (GraphInterrupt _))) -> (SubgraphInterrupted, Nothing)
  (_, Just (GraphDrained _)) -> (SubgraphDrained, Nothing)
  _ -> (SubgraphFailed, Just (T.dropWhileEnd (== '\n') (T.pack (displayException e))))

-- | The terminal status carried by a parent task result: interrupts win over an
-- error, an error gives 'SubgraphFailed' with its text, and otherwise the
-- subgraph is 'SubgraphCompleted'.
terminalFromResult :: Aeson.Value -> (SubgraphStatus, Maybe Text)
terminalFromResult v
  | hasInterrupts = (SubgraphInterrupted, Nothing)
  | Just (Aeson.String err) <- field "error" = (SubgraphFailed, Just err)
  | otherwise = (SubgraphCompleted, Nothing)
  where
    field k = case v of
      Aeson.Object o -> KeyMap.lookup (Key.fromText k) o
      _ -> Nothing
    hasInterrupts = case field "interrupts" of
      Just (Aeson.Array a) -> not (null a)
      _ -> False

-- | The agent name in the metadata of a task payload, when present.
agentNameOf :: Aeson.Value -> Maybe Text
agentNameOf v = case v of
  Aeson.Object o
    | Just (Aeson.Object m) <- KeyMap.lookup "metadata" o
    , Just (Aeson.String a) <- KeyMap.lookup "lc_agent_name" m ->
        Just a
  _ -> Nothing

-- | The tool-call identifier carried by the input of a task payload, when its
-- @input@ holds a @tool_call@ object with an @id@.
toolCallIdOf :: Aeson.Value -> Maybe Text
toolCallIdOf v = case v of
  Aeson.Object o
    | Just (Aeson.Object i) <- KeyMap.lookup "input" o
    , Just (Aeson.Object tc) <- KeyMap.lookup "tool_call" i
    , Just (Aeson.String tid) <- KeyMap.lookup "id" tc ->
        Just tid
  _ -> Nothing

-- | Set the cause of a @started@ payload: 'CauseToolCall' when the task input
-- carries a tool call and the namespace names a subagent, nothing otherwise.
withCause :: Aeson.Value -> LifecyclePayload -> LifecyclePayload
withCause v p = case (agentNameOf v, toolCallIdOf v) of
  (Just _, Just tcid) -> p {lifecycleCause = Just (CauseToolCall tcid)}
  _ -> p

-- | The @lifecycle@ transformer for a scope. From the @tasks@ events it emits a
-- @started@ payload once per namespace strictly below the scope, at every depth,
-- and a terminal payload once per opened namespace, from the parent task
-- result (interrupts win over an error). Finalizing completes the namespaces
-- still open; failing maps a graph interrupt to @interrupted@, a drained run to
-- @drained@ and any other error to @failed@. It removes the @tasks@ events from
-- the main log.
lifecycleTransformer :: TransformerFactory mux
lifecycleTransformer (Namespace scope) = do
  ch <- newChannel "lifecycle" :: IO (StreamChannel LifecyclePayload)
  st <- newTasksState
  let depth = length scope
      terminal ns (status, err) = do
        open <- readIORef (tsOpen st)
        ident <- readIORef (tsParentIdentity st)
        let node = fst (parseNsSegment (last ns))
        channelPush
          ch
          LifecyclePayload
            { lifecycleEvent = status
            , lifecycleNamespace = ns
            , lifecycleGraphName = Just (Map.findWithDefault node ns ident)
            , lifecycleTriggerCallId = Map.lookup ns open
            , lifecycleCause = Nothing
            , lifecycleError = err
            }
        atomicModifyIORef' (tsOpen st) (\m -> (Map.delete ns m, ()))
      endAll outcome = do
        open <- readIORef (tsOpen st)
        forM_ (Map.keys open) $ \ns -> terminal ns outcome
      process ev = case eventData ev of
        EventPart (PayloadTasks v) -> do
          let ns = eventNamespace ev
          if scope `isPrefixOf` ns && length ns > depth
            then noteTaskNamespace st (agentNameOf v) ns >>= mapM_ (channelPush ch . withCause v)
            else pure ()
          case v of
            Aeson.Object o
              | KeyMap.member "result" o
              , Just (Aeson.String tid) <- KeyMap.lookup "id" o -> do
                  open <- readIORef (tsOpen st)
                  forM_ [cns | (cns, t) <- Map.toList open, t == tid, init cns == ns] $ \cns ->
                    terminal cns (terminalFromResult v)
            _ -> pure ()
          pure False
        _ -> pure True
  pure
    (baseTransformer "lifecycle")
      { stModes = [StreamTasks]
      , stNative = True
      , stInit = pure (Map.singleton "lifecycle" (Projection ch))
      , stProcess = process
      , stFinalize = endAll (SubgraphCompleted, Nothing)
      , stFail = endAll . statusFromException
      }

-- | The handle of a discovered subgraph: its path, its optional graph name, its
-- optional trigger call identifier and its status, with the projections of its
-- own nested run. The nested run is a child multiplexer that shares the event
-- objects of the parent and never numbers them.
data SubgraphRunStream = SubgraphRunStream
  { subgraphPath :: [Text]
  -- ^ The namespace of the subgraph below the root.
  , subgraphGraphName :: Maybe Text
  -- ^ The graph name: the agent name or the parsed node name.
  , subgraphTriggerCallId :: Maybe Text
  -- ^ The identifier of the task that triggered the subgraph.
  , subgraphStatusRef :: IORef SubgraphStatus
  , subgraphErrorRef :: IORef (Maybe Text)
  , subgraphMux :: StreamMux
  -- ^ The child multiplexer of the nested run.
  }

-- | The current status of a subgraph handle.
subgraphStatus :: SubgraphRunStream -> IO SubgraphStatus
subgraphStatus = readIORef . subgraphStatusRef

-- | The error text of a failed subgraph, empty otherwise.
subgraphError :: SubgraphRunStream -> IO (Maybe Text)
subgraphError = readIORef . subgraphErrorRef

-- | The projections of the nested run by key, such as a @subgraphs@ projection
-- holding the grandchildren.
subgraphExtensions :: SubgraphRunStream -> Map Text Projection
subgraphExtensions = muxProjections . subgraphMux

-- | The event log of the nested run: the events of the subgraph's namespace and
-- deeper, as the parent saw them.
subgraphEvents :: SubgraphRunStream -> StreamChannel ProtocolEvent
subgraphEvents = muxLog . subgraphMux

-- | The @subgraphs@ transformer for a scope. The first @tasks@ event of a
-- namespace one level below the scope creates a handle: a child multiplexer is
-- made from the factories, the handle is pushed on the @subgraphs@ projection,
-- and from then on the events of that namespace and deeper are forwarded to the
-- child (without a new sequence number) until the handle is terminal. A deeper
-- namespace is therefore discovered by the child, on the handle's own
-- projection. The parent task result sets the terminal status; finalizing
-- completes the open handles and failing maps the error as the lifecycle does.
-- When the multiplexer cannot make a child ('ChildMuxNeedsFactories') no handle
-- is emitted for the namespace. The transformer must be bound to its
-- multiplexer ('stBind') to discover anything. It keeps every event in the log.
subgraphTransformer :: TransformerFactory StreamMux
subgraphTransformer (Namespace scope) = do
  ch <- newChannel "subgraphs" :: IO (StreamChannel SubgraphRunStream)
  st <- newTasksState
  muxRef <- newIORef Nothing
  handles <- newIORef (Map.empty :: Map [Text] SubgraphRunStream)
  let depth = length scope
      quietly :: IO () -> IO ()
      quietly act = do
        r <- try act
        case r of
          Left (_ :: SomeException) -> pure ()
          Right () -> pure ()
      finish h (status, err) = do
        current <- readIORef (subgraphStatusRef h)
        when (current == SubgraphStarted) $ do
          atomicModifyIORef' (subgraphStatusRef h) (const (status, ()))
          atomicModifyIORef' (subgraphErrorRef h) (const (err, ()))
          quietly (muxClose (subgraphMux h))
      openHandles = Map.elems <$> readIORef handles
      discover ev v = do
        let ns = eventNamespace ev
        when (scope `isPrefixOf` ns && length ns == depth + 1) $ do
          payload <- noteTaskNamespace st (agentNameOf v) ns
          mmux <- readIORef muxRef
          forM_ ((,) <$> payload <*> mmux) $ \(p, parent) -> do
            made <- try (muxMakeChild parent (Namespace ns))
            case made of
              Left ChildMuxNeedsFactories -> pure ()
              Left other -> throwIO other
              Right child -> do
                statusRef <- newIORef SubgraphStarted
                errRef <- newIORef Nothing
                let h =
                      SubgraphRunStream
                        { subgraphPath = ns
                        , subgraphGraphName = lifecycleGraphName p
                        , subgraphTriggerCallId = lifecycleTriggerCallId p
                        , subgraphStatusRef = statusRef
                        , subgraphErrorRef = errRef
                        , subgraphMux = child
                        }
                atomicModifyIORef' handles (\m -> (Map.insert ns h m, ()))
                channelPush ch h
      forward ev = do
        hs <- readIORef handles
        let ns = eventNamespace ev
        forM_ [h | (path, h) <- Map.toList hs, length path == depth + 1, path `isPrefixOf` ns] $ \h -> do
          current <- readIORef (subgraphStatusRef h)
          when (current == SubgraphStarted) $ () <$ muxPush (subgraphMux h) ev
      settle ev v = case v of
        Aeson.Object o
          | eventNamespace ev == scope
          , KeyMap.member "result" o
          , Just (Aeson.String tid) <- KeyMap.lookup "id" o -> do
              hs <- openHandles
              forM_ [h | h <- hs, subgraphTriggerCallId h == Just tid] $ \h ->
                finish h (terminalFromResult v)
        _ -> pure ()
      process ev = do
        case eventData ev of
          EventPart (PayloadTasks v) -> discover ev v
          _ -> pure ()
        forward ev
        case eventData ev of
          EventPart (PayloadTasks v) -> settle ev v
          _ -> pure ()
        pure True
      endAll outcome = do
        hs <- openHandles
        forM_ hs (`finish` outcome)
  pure
    (baseTransformer "subgraphs")
      { stModes = [StreamTasks]
      , stNative = True
      , stInit = pure (Map.singleton "subgraphs" (Projection ch))
      , stProcess = process
      , stFinalize = endAll (SubgraphCompleted, Nothing)
      , stFail = \e -> do
          hs <- openHandles
          forM_ hs $ \h -> do
            current <- readIORef (subgraphStatusRef h)
            when (current == SubgraphStarted) $ do
              let (status, err) = statusFromException e
              atomicModifyIORef' (subgraphStatusRef h) (const (status, ()))
              atomicModifyIORef' (subgraphErrorRef h) (const (err, ()))
              quietly (muxFail (subgraphMux h) e)
      , stBind = writeIORef muxRef . Just
      }
