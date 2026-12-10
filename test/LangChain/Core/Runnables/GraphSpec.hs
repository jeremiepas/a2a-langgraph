-- | Tests for the drawable graph types.
module LangChain.Core.Runnables.GraphSpec (spec) where

import qualified Data.Map.Strict as Map
import Test.Hspec (Spec, describe, it, shouldBe)

import LangChain.Core.Runnables.Graph.Types
  ( Edge (..)
  , Graph (..)
  , Node (..)
  , NodeData (..)
  , NodeStyles (..)
  , defaultNodeStyles
  , emptyGraph
  )

-- | A graph of two nodes and one edge.
twoNodeGraph :: Graph
twoNodeGraph = emptyGraph
  { graphNodes = Map.fromList [("a", nodeA), ("b", nodeB)]
  , graphEdges = [Edge "a" "b" Nothing False]
  }
  where
    nodeA = Node "a" "a" (Just (NodeSchema "AInput")) Nothing
    nodeB = Node "b" "b" Nothing Nothing

spec :: Spec
spec = describe "the drawable graph types" $ do
  it "builds a graph with two nodes and one edge" $ do
    Map.keys (graphNodes twoNodeGraph) `shouldBe` ["a", "b"]
    graphEdges twoNodeGraph `shouldBe` [Edge "a" "b" Nothing False]
  it "starts from an empty graph" $
    (Map.null (graphNodes emptyGraph), graphEdges emptyGraph) `shouldBe` (True, [])
  it "keeps the optional data of a node" $
    fmap nodeData (Map.lookup "a" (graphNodes twoNodeGraph))
      `shouldBe` Just (Just (NodeSchema "AInput"))
  it "has the default node styles" $
    (nodeStyleDefault defaultNodeStyles, nodeStyleFirst defaultNodeStyles, nodeStyleLast defaultNodeStyles)
      `shouldBe` ("fill:#f2f0ff,line-height:1.2", "fill-opacity:0", "fill:#bfb6fc")
