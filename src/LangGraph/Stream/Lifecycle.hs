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
  ) where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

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
