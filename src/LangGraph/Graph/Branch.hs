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
-- | The conditional edges of a graph: routing functions, path maps and destination checks.
module LangGraph.Graph.Branch
  ( PathMap (..)
  , RouteKey
  , BranchDestination (..)
  , BranchSpec (..)
  , BranchError (..)
  , Routed (..)
  , startNode
  , endNode
  , branchSpec
  , normalizePathMap
  , resolveDestinations
  , runBranch
  ) where

import Control.Exception (Exception (displayException), throwIO)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Types (GraphError (InvalidUpdateError), Send (..), Value)

-- | The name of the entry node of a graph (the Python @START@).
startNode :: Text
startNode = "__start__"

-- | The name of the exit node of a graph (the Python @END@).
endNode :: Text
endNode = "__end__"

-- | A path map: it translates the keys a routing function returns into node
-- names.
data PathMap
  = -- | Each key names the node it routes to.
    PathMapNames (Map Text Text)
  | -- | A list of node names; every name maps to itself.
    PathMapList [Text]
  deriving stock (Eq, Show)

-- | A key a routing function returns, resolved by the path map.
type RouteKey = Text

-- | One destination a routing function returns.
data BranchDestination
  = -- | The routing function returned nothing (the Python @None@).
    DestinationNone
  | -- | A key to resolve by the path map, or a node name when there is none.
    DestinationKey RouteKey
  | -- | A 'Send', which passes through unchanged.
    DestinationSend (Send Value)
  deriving stock (Eq, Show)

-- | A conditional edge: a routing function and its path map, already
-- normalized to a key-to-node map.
data BranchSpec = BranchSpec
  { -- | The routing function: it sees the state as the source node left it and
    -- returns one destination or several (a list of one is a single one).
    branchPath :: Value -> IO [BranchDestination]
  , -- | The normalized path map, or 'Nothing' when the returned value is the
    -- node name.
    branchPathMap :: Maybe (Map RouteKey Text)
  }

-- | A destination a conditional edge cannot resolve.
data BranchError
  = -- | A key absent from the path map.
    BranchUnknownKey RouteKey
  | -- | The routing function returned @None@ or @START@.
    BranchInvalidDestination
  deriving stock (Eq, Show)

-- | The messages follow the Python @KeyError@ and @ValueError@ texts.
instance Exception BranchError where
  displayException (BranchUnknownKey key) = "Unknown path-map key: " <> Text.unpack key
  displayException BranchInvalidDestination = "Branch did not return a valid destination"

-- | A resolved destination: a node to run or a send to schedule.
data Routed
  = -- | Route to the node of this name.
    RoutedNode Text
  | -- | Schedule this send.
    RoutedSend (Send Value)
  deriving stock (Eq, Show)

-- | Normalize a path map once: a list maps each name to itself.
normalizePathMap :: PathMap -> Map RouteKey Text
normalizePathMap (PathMapNames names) = names
normalizePathMap (PathMapList names) = Map.fromList [(name, name) | name <- names]

-- | A conditional edge from a routing function and an optional path map.
branchSpec :: (Value -> IO [BranchDestination]) -> Maybe PathMap -> BranchSpec
branchSpec path pathMap = BranchSpec {branchPath = path, branchPathMap = normalizePathMap <$> pathMap}

-- | Resolve the destinations in order through the path map. A key absent from
-- the map, a @None@ and @START@ are 'BranchError's; a 'Send' passes through
-- unchanged, and a 'Send' to @END@ is an 'InvalidUpdateError'.
resolveDestinations ::
  Maybe (Map RouteKey Text) -> [BranchDestination] -> Either (Either GraphError BranchError) [Routed]
resolveDestinations pathMap = traverse resolve
  where
    resolve DestinationNone = Left (Right BranchInvalidDestination)
    resolve (DestinationSend send)
      | sendNode send == endNode = Left (Left (InvalidUpdateError "Cannot send a packet to the END node"))
      | otherwise = Right (RoutedSend send)
    resolve (DestinationKey key) = case pathMap of
      Nothing -> node key
      Just names -> maybe (Left (Right (BranchUnknownKey key))) node (Map.lookup key names)
    node name
      | name == startNode = Left (Right BranchInvalidDestination)
      | otherwise = Right (RoutedNode name)

-- | Run the routing function on the state and resolve its destinations. A
-- destination that cannot be resolved throws 'BranchError' (or the
-- 'GraphError' for a send to @END@) and nothing is scheduled.
runBranch :: BranchSpec -> Value -> IO [Routed]
runBranch spec state = do
  destinations <- branchPath spec state
  case resolveDestinations (branchPathMap spec) destinations of
    Left (Left err) -> throwIO err
    Left (Right err) -> throwIO err
    Right routed -> pure routed
