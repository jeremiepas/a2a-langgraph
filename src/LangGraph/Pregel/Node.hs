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
-- | The node declaration of the graph engine: its channels, triggers, writers and policies.
module LangGraph.Pregel.Node
  ( NodeBody
  , NodeResult (..)
  , NodeChannels (..)
  , NodeWriter
  , Node (..)
  , mkNode
  , nodeChannelNames
  , nodeInput
  , nodeTriggered
  , triggeredNodes
  , adaptNodeResult
  , nodeResultWrites
  , runNodeAttempt
  ) where

import Data.Aeson qualified as Aeson
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Pregel.Timeout (runWithTimeout)
import LangGraph.Types
  ( CachePolicy
  , Command
  , RetryPolicy
  , RunConfig
  , TimeoutPolicy
  , Value
  )

-- | The body of a node: a function from its input and the run configuration to
-- an @IO@ result. The run configuration is an explicit argument; no ambient
-- process-wide context is read.
type NodeBody = Value -> RunConfig -> IO NodeResult

-- | What a node body returns: a state update, a command, or a list mixing both.
data NodeResult
  = -- | A state update.
    NodeUpdate Value
  | -- | A command, applying its update and routing to its goto target.
    NodeCommand Command
  | -- | A list of updates and commands, applied in order and never written as
    --   one opaque value.
    NodeResults [NodeResult]
  deriving stock (Eq, Show)

-- | The channels a node reads: one channel gives its value as the node input,
-- several channels give a map from channel name to value.
data NodeChannels
  = -- | The node subscribes to a single channel and receives its value.
    NodeSingle Text
  | -- | The node reads several channels and receives a map of name to value.
    NodeMany [Text]
  deriving stock (Eq, Show)

-- | A writer of a node: it receives the value the node produced and the run
-- configuration, and performs the channel writes of one entry. A writer does
-- not change the node result.
type NodeWriter = Value -> RunConfig -> IO ()

-- | The declaration of a node of the graph.
data Node = Node
  { -- | The name of the node.
    nodeName :: Text
  , -- | The channels the node reads to build its input.
    nodeChannels :: NodeChannels
  , -- | The channels that trigger the node when written. A channel that is read
    --   but not listed here is available without causing the node to run.
    nodeTriggers :: [Text]
  , -- | The optional mapper applied to the assembled input before the body runs.
    nodeMapper :: Maybe (Value -> Value)
  , -- | The body of the node.
    nodeBody :: NodeBody
  , -- | The writers that turn the node result into channel writes.
    nodeWriters :: [NodeWriter]
  , -- | The retry policies of the node, tried in order.
    nodeRetryPolicies :: [RetryPolicy]
  , -- | The cache policy of the node, if any.
    nodeCachePolicy :: Maybe CachePolicy
  , -- | The timeout policy applied to each attempt of the node, if any.
    nodeTimeout :: Maybe TimeoutPolicy
  , -- | The tags of the node.
    nodeTags :: [Text]
  , -- | The metadata of the node.
    nodeMetadata :: Map Text Value
  , -- | The name of the error-handler node, if any.
    nodeErrorHandler :: Maybe Text
  , -- | The names of the subgraphs the node calls directly.
    nodeSubgraphs :: [Text]
  }

-- | A node that reads and is triggered by the given channels, with no mapper,
-- writer, policy, tag, metadata, error handler or subgraph.
mkNode :: Text -> NodeChannels -> [Text] -> NodeBody -> Node
mkNode name channels triggers body =
  Node
    { nodeName = name
    , nodeChannels = channels
    , nodeTriggers = triggers
    , nodeMapper = Nothing
    , nodeBody = body
    , nodeWriters = []
    , nodeRetryPolicies = []
    , nodeCachePolicy = Nothing
    , nodeTimeout = Nothing
    , nodeTags = []
    , nodeMetadata = Map.empty
    , nodeErrorHandler = Nothing
    , nodeSubgraphs = []
    }

-- | The names of the channels a node reads, in order.
nodeChannelNames :: NodeChannels -> [Text]
nodeChannelNames (NodeSingle name) = [name]
nodeChannelNames (NodeMany names) = names

-- | Assemble the input of a node from the channel values: the value itself for
-- a single-channel node, a map of channel name to value for several channels,
-- then the mapper when present. A channel with no value is absent from the map
-- and gives @null@ for a single channel.
nodeInput :: Node -> Map Text Value -> Value
nodeInput node values = fromMaybe id (nodeMapper node) assembled
  where
    assembled = case nodeChannels node of
      NodeSingle name -> Map.findWithDefault Aeson.Null name values
      NodeMany names ->
        Aeson.toJSON (Map.filterWithKey (\k _ -> k `elem` names) values)

-- | Run a node on the channel values: assemble its input with 'nodeInput' (so
-- the mapper runs after assembly and before the body), call the body with the
-- run configuration, and flatten the result into the ordered list of its
-- updates and commands.
adaptNodeResult :: Node -> Map Text Value -> RunConfig -> IO [NodeResult]
adaptNodeResult node values config =
  nodeResultWrites <$> nodeBody node (nodeInput node values) config

-- | Run one attempt of a node on the channel values under the timeout policy
-- the node stores. The policy is applied to each attempt, so a retry runs it
-- again; an expired attempt fails with a node timeout carrying the node name.
runNodeAttempt :: Node -> Map Text Value -> RunConfig -> IO [NodeResult]
runNodeAttempt node values config =
  runWithTimeout (nodeName node) (nodeTimeout node) (adaptNodeResult node values config)

-- | Whether a node runs in the next step, given the channels written in the
-- current step: exactly when one of its trigger channels was written. A channel
-- the node only reads never schedules it, and a node with no trigger written
-- does not run.
nodeTriggered :: [Text] -> Node -> Bool
nodeTriggered written node = any (`elem` written) (nodeTriggers node)

-- | The nodes scheduled for the next step by the channels written, in the
-- order given.
triggeredNodes :: [Text] -> [Node] -> [Node]
triggeredNodes written = filter (nodeTriggered written)

-- | Flatten a node result into the ordered list of its updates and commands,
-- so a list is applied in order and a list of one equals the single form.
nodeResultWrites :: NodeResult -> [NodeResult]
nodeResultWrites (NodeResults results) = concatMap nodeResultWrites results
nodeResultWrites result = [result]
