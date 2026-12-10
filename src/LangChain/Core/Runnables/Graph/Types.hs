-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The drawable graph of a runnable: 'Node's, 'Edge's and the 'Graph' that holds
-- them, plus the 'CurveStyle' and 'NodeStyles' used when drawing it.
--
-- Follows @Graph@, @Node@, @Edge@, @CurveStyle@ and @NodeStyles@ of
-- @langchain_core/runnables/graph.py@. This module imports no other module of the
-- change, so the data of a node is kept as a generic 'Value' rather than a
-- concrete runnable type.
module LangChain.Core.Runnables.Graph.Types
  ( -- * The graph
    Graph (..)
  , emptyGraph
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
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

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
