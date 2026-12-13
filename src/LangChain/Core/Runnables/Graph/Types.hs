-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The drawable graph of a runnable: @Node@s, @Edge@s and the @Graph@ that holds
-- them, plus the 'CurveStyle' and @NodeStyles@ used when drawing it.
--
-- Follows @Graph@, @Node@, @Edge@, @CurveStyle@ and @NodeStyles@ of
-- @langchain_core/runnables/graph.py@. This module imports no other module of the
-- change, so the data of a node is kept as a generic 'Value' rather than a
-- concrete runnable type.
module LangChain.Core.Runnables.Graph.Types
  ( -- * The graph
    Graph (..)
  , emptyGraph
  , addNode
  , addEdge
  , extend
  , reid
  , firstNode
  , lastNode
  , trimFirst
  , trimLast
  , -- * A node
    Node (..)
  , NodeData (..)
  , -- * An edge
    Edge (..)
  , -- * Drawing styles
    CurveStyle (..)
  , NodeStyles (..)
  , defaultNodeStyles
  ) where

import Data.Aeson (Value)
import Data.Char (isHexDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | The data a node carries: the runnable it stands for or the name of a schema.
-- A node with no data holds 'Nothing' in 'nodeData'.
data NodeData
  = -- | A runnable, held as a generic value.
    NodeRunnable !Value
  | -- | The name of an input or output schema.
    NodeSchema !Text
  deriving stock (Eq, Show)

-- | A node of a graph.
data Node = Node
  { -- | The unique identifier of the node.
    nodeId :: !Text
  , -- | The display name of the node.
    nodeName :: !Text
  , -- | The optional data of the node.
    nodeData :: !(Maybe NodeData)
  , -- | The optional metadata of the node.
    nodeMetadata :: !(Maybe (Map Text Value))
  }
  deriving stock (Eq, Show)

-- | An edge of a graph, from a source node to a target node.
data Edge = Edge
  { -- | The identifier of the source node.
    edgeSource :: !Text
  , -- | The identifier of the target node.
    edgeTarget :: !Text
  , -- | The optional label of the edge.
    edgeLabel :: !(Maybe Text)
  , -- | Whether the edge is conditional.
    edgeConditional :: !Bool
  }
  deriving stock (Eq, Show)

-- | A graph: its nodes keyed by identifier, and its edges in insertion order.
data Graph = Graph
  { -- | The nodes of the graph, keyed by 'nodeId'.
    graphNodes :: !(Map Text Node)
  , -- | The edges of the graph.
    graphEdges :: ![Edge]
  }
  deriving stock (Eq, Show)

-- | The graph with no node and no edge.
emptyGraph :: Graph
emptyGraph = Graph Map.empty []

-- | Add a node to a graph. Fails with @Node with id \<id\> already exists@ when
-- the identifier is already used (@Graph.add_node@).
addNode :: Node -> Graph -> Either Text Graph
addNode node g
  | Map.member (nodeId node) (graphNodes g) =
      Left ("Node with id " <> nodeId node <> " already exists")
  | otherwise = Right g {graphNodes = Map.insert (nodeId node) node (graphNodes g)}

-- | Add an edge to a graph. Fails when its source or its target is not a node
-- of the graph (@Graph.add_edge@).
addEdge :: Edge -> Graph -> Either Text Graph
addEdge e g
  | not (Map.member (edgeSource e) (graphNodes g)) =
      Left ("Source node " <> edgeSource e <> " not in graph")
  | not (Map.member (edgeTarget e) (graphNodes g)) =
      Left ("Target node " <> edgeTarget e <> " not in graph")
  | otherwise = Right g {graphEdges = graphEdges g ++ [e]}

-- | Add the nodes and edges of a subgraph, prefixing every identifier with
-- @prefix:@ when the prefix is not empty (@Graph.extend@). The first and last
-- nodes of the subgraph are not returned; callers read them from the subgraph.
extend :: Text -> Graph -> Graph -> Graph
extend prefix sub g =
  g
    { graphNodes = Map.union (graphNodes g) (Map.fromList (map renameNode (Map.elems (graphNodes sub))))
    , graphEdges = graphEdges g ++ map renameEdge (graphEdges sub)
    }
  where
    prefixed i = if T.null prefix then i else prefix <> ":" <> i
    renameNode n = let n' = n {nodeId = prefixed (nodeId n)} in (nodeId n', n')
    renameEdge e = e {edgeSource = prefixed (edgeSource e), edgeTarget = prefixed (edgeTarget e)}

-- | Re-identify the nodes with readable names (@Graph.reid@). A node whose
-- identifier is a UUID takes its name, or @name_1@, @name_2@ ... when the name
-- repeats, numbered in identifier order; other identifiers are kept.
reid :: Graph -> Graph
reid g = g {graphNodes = Map.fromList [(nodeId n, n) | n <- renamed], graphEdges = map renameEdge (graphEdges g)}
  where
    byName = Map.fromListWith (flip (++)) [(nodeName n, [nodeId n]) | n <- Map.elems (graphNodes g)]
    labels = Map.fromList
      [ (i, label)
      | (name, ids) <- Map.toList byName
      , (k, i) <- zip [1 :: Int ..] ids
      , let label = case ids of
              [_] -> name
              _ -> name <> "_" <> T.pack (show k)
      ]
    newId i
      | isUuid i = Map.findWithDefault i i labels
      | otherwise = i
    renamed = [n {nodeId = newId (nodeId n)} | n <- Map.elems (graphNodes g)]
    renameEdge e = e {edgeSource = newId (edgeSource e), edgeTarget = newId (edgeTarget e)}

-- | The single node that no edge targets, or 'Nothing' when there is none or
-- more than one (@Graph.first_node@).
firstNode :: Graph -> Maybe Node
firstNode = soleCandidate edgeTarget edgeSource []

-- | The single node that no edge starts from, or 'Nothing' when there is none or
-- more than one (@Graph.last_node@).
lastNode :: Graph -> Maybe Node
lastNode = soleCandidate edgeSource edgeTarget []

-- | Remove the first node when another first candidate would exist without it
-- and it has exactly one outgoing edge; the connected edges go with it
-- (@Graph.trim_first_node@). Otherwise the graph is unchanged.
trimFirst :: Graph -> Graph
trimFirst g = case firstNode g of
  Just n
    | Just _ <- soleCandidate edgeTarget edgeSource [nodeId n] g
    , length (filter ((== nodeId n) . edgeSource) (graphEdges g)) == 1 ->
        removeNode n g
  _ -> g

-- | Remove the last node when another last candidate would exist without it
-- and it has exactly one incoming edge; the connected edges go with it
-- (@Graph.trim_last_node@). Otherwise the graph is unchanged.
trimLast :: Graph -> Graph
trimLast g = case lastNode g of
  Just n
    | Just _ <- soleCandidate edgeSource edgeTarget [nodeId n] g
    , length (filter ((== nodeId n) . edgeTarget) (graphEdges g)) == 1 ->
        removeNode n g
  _ -> g

-- | The only node, outside the excluded identifiers, that is not the @hit@ end
-- of an edge whose @other@ end is not excluded.
soleCandidate :: (Edge -> Text) -> (Edge -> Text) -> [Text] -> Graph -> Maybe Node
soleCandidate hit other excluded g =
  case [ n
       | n <- Map.elems (graphNodes g)
       , nodeId n `notElem` excluded
       , nodeId n `notElem` hits
       ] of
    [n] -> Just n
    _ -> Nothing
  where
    hits = [hit e | e <- graphEdges g, other e `notElem` excluded]

-- | Remove a node and every edge connected to it.
removeNode :: Node -> Graph -> Graph
removeNode n g = g
  { graphNodes = Map.delete (nodeId n) (graphNodes g)
  , graphEdges = [e | e <- graphEdges g, edgeSource e /= nodeId n, edgeTarget e /= nodeId n]
  }

-- | Whether a text has the shape of a UUID: 8-4-4-4-12 hexadecimal digits.
isUuid :: Text -> Bool
isUuid t = map T.length (T.splitOn "-" t) == [8, 4, 4, 4, 12] && T.all (\c -> c == '-' || isHexDigit c) t

-- | The curve used to join the nodes when a graph is drawn, named as in Mermaid.
data CurveStyle
  = CurveBasis
  | CurveBumpX
  | CurveBumpY
  | CurveCardinal
  | CurveCatmullRom
  | CurveLinear
  | CurveMonotoneX
  | CurveMonotoneY
  | CurveNatural
  | CurveStep
  | CurveStepAfter
  | CurveStepBefore
  deriving stock (Eq, Show, Enum, Bounded)

-- | The Mermaid styles of the nodes of a drawn graph.
data NodeStyles = NodeStyles
  { -- | The style of an ordinary node.
    nodeStyleDefault :: !Text
  , -- | The style of the first node.
    nodeStyleFirst :: !Text
  , -- | The style of the last node.
    nodeStyleLast :: !Text
  }
  deriving stock (Eq, Show)

-- | The default node styles of @NodeStyles@ in @graph.py@.
defaultNodeStyles :: NodeStyles
defaultNodeStyles = NodeStyles
  { nodeStyleDefault = "fill:#f2f0ff,line-height:1.2"
  , nodeStyleFirst = "fill-opacity:0"
  , nodeStyleLast = "fill:#bfb6fc"
  }
