-- | Tests for the drawable graph types.
module LangChain.Core.Runnables.GraphSpec (spec) where

import Data.Aeson (Value (Null))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (Positive (..), property, (===))
import qualified Data.Text as T

import Data.List.NonEmpty (NonEmpty (..))
import LangChain.Core.Runnables.Base
  ( parallelGraph
  , runnableGraph
  , runnableLambda
  , runnableSequence
  , sequenceGraph
  , withName
  )
import LangChain.Core.Runnables.Types (ValueRunnable)
import LangChain.Core.Runnables.Graph.Types
  ( Edge (..)
  , Graph (..)
  , Node (..)
  , NodeData (..)
  , NodeStyles (..)
  , addEdge
  , addNode
  , defaultNodeStyles
  , emptyGraph
  , extend
  , firstNode
  , lastNode
  , reid
  , trimFirst
  , trimLast
  )

-- | The identity runnable.
identity :: ValueRunnable
identity = runnableLambda (\value _ -> pure value)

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
  it "refuses a duplicate identifier with Node with id <id> already exists" $
    addNode (Node "a" "other" Nothing Nothing) twoNodeGraph
      `shouldBe` Left "Node with id a already exists"
  it "adds a node with a new identifier" $
    fmap (Map.keys . graphNodes) (addNode (Node "c" "c" Nothing Nothing) twoNodeGraph)
      `shouldBe` Right ["a", "b", "c"]
  it "refuses an edge whose source or target is missing" $ do
    addEdge (Edge "x" "b" Nothing False) twoNodeGraph `shouldBe` Left "Source node x not in graph"
    addEdge (Edge "a" "y" Nothing False) twoNodeGraph `shouldBe` Left "Target node y not in graph"
    fmap (length . graphEdges) (addEdge (Edge "b" "a" Nothing True) twoNodeGraph) `shouldBe` Right 2
  it "extends a subgraph with a prefix" $ do
    let g = extend "sub" twoNodeGraph emptyGraph
    Map.keys (graphNodes g) `shouldBe` ["sub:a", "sub:b"]
    graphEdges g `shouldBe` [Edge "sub:a" "sub:b" Nothing False]
    fmap nodeName (Map.lookup "sub:a" (graphNodes g)) `shouldBe` Just "a"
  it "extends without a prefix keeping the identifiers" $
    Map.keys (graphNodes (extend "" twoNodeGraph emptyGraph)) `shouldBe` ["a", "b"]
  it "re-ids repeated names name_1, name_2" $ do
    let u1 = "00000000-0000-0000-0000-000000000001"
        u2 = "00000000-0000-0000-0000-000000000002"
        u3 = "00000000-0000-0000-0000-000000000003"
        g = emptyGraph
          { graphNodes = Map.fromList
              [ (u1, Node u1 "step" Nothing Nothing)
              , (u2, Node u2 "step" Nothing Nothing)
              , (u3, Node u3 "end" Nothing Nothing)
              , ("keep", Node "keep" "step" Nothing Nothing)
              ]
          , graphEdges = [Edge u1 u2 Nothing False, Edge u2 u3 Nothing False]
          }
        r = reid g
    Map.keys (graphNodes r) `shouldBe` ["end", "keep", "step_1", "step_2"]
    graphEdges r `shouldBe` [Edge "step_1" "step_2" Nothing False, Edge "step_2" "end" Nothing False]
  it "finds __start__ as first and __end__ as last in the cyclic ask/answer graph" $ do
    fmap nodeId (firstNode askGraph) `shouldBe` Just "__start__"
    fmap nodeId (lastNode askGraph) `shouldBe` Just "__end__"
  it "leaves the graph unchanged when the only first candidate has one outgoing edge" $ do
    trimFirst askGraph `shouldBe` askGraph
    trimLast askGraph `shouldBe` askGraph
  it "trims the first and last nodes of a chain with its edges" $ do
    let chain = mkGraph ["s", "a", "b", "e"] [("s", "a"), ("a", "b"), ("b", "e")]
    Map.keys (graphNodes (trimFirst chain)) `shouldBe` ["a", "b", "e"]
    map edgeSource (graphEdges (trimFirst chain)) `shouldBe` ["a", "b"]
    Map.keys (graphNodes (trimLast chain)) `shouldBe` ["a", "b", "s"]
    graphEdges (trimLast chain) `shouldBe` [Edge "s" "a" Nothing False, Edge "a" "b" Nothing False]
  it "does not trim a first node with two outgoing edges" $ do
    let g = mkGraph ["s", "a", "b"] [("s", "a"), ("s", "b")]
    trimFirst g `shouldBe` g
  it "returns no first and no last node for a cycle" $ do
    let cyc = mkGraph ["a", "b"] [("a", "b"), ("b", "a")]
    firstNode cyc `shouldBe` Nothing
    lastNode cyc `shouldBe` Nothing
    trimFirst cyc `shouldBe` cyc
    trimLast cyc `shouldBe` cyc
  it "finds the ends of any chain and trims exactly them" $
    property $ \(Positive (size :: Int)) ->
      let ids = [T.pack ("n" <> show i) | i <- [1 .. size + 2]]
          chain = mkGraph ids (zip ids (drop 1 ids))
          trimmed = trimLast (trimFirst chain)
       in (fmap nodeId (firstNode chain), fmap nodeId (lastNode chain), Map.keys (graphNodes trimmed))
            === (Just (T.pack "n1"), Just (T.pack ("n" <> show (size + 2))), Map.keys (Map.fromList [(i, ()) | i <- drop 1 (take (size + 1) ids)]))
  it "refuses any identifier that is already present" $
    property $ \(name :: String) ->
      let node = Node (T.pack name) (T.pack name) Nothing Nothing
       in fmap (const ()) (addNode node emptyGraph >>= addNode node)
            === Left (T.pack ("Node with id " <> name <> " already exists"))
  it "builds the three-node graph of a leaf, sequence and parallel map" $ do
    let leaf = runnableGraph (withName "StrOutputParser" identity)
    Map.keys (graphNodes leaf) `shouldBe`
      ["StrOutputParser", "StrOutputParserInput", "StrOutputParserOutput"]
    graphEdges leaf `shouldBe`
      [ Edge "StrOutputParserInput" "StrOutputParser" Nothing False
      , Edge "StrOutputParser" "StrOutputParserOutput" Nothing False
      ]
    Map.lookup "StrOutputParser" (graphNodes leaf) `shouldBe`
      Just (Node "StrOutputParser" "StrOutputParser" (Just (NodeRunnable Null)) Nothing)
    Map.lookup "StrOutputParserInput" (graphNodes leaf) `shouldBe`
      Just (Node "StrOutputParserInput" "StrOutputParserInput" (Just (NodeSchema "StrOutputParserInput")) Nothing)
    Map.lookup "StrOutputParserOutput" (graphNodes leaf) `shouldBe`
      Just (Node "StrOutputParserOutput" "StrOutputParserOutput" (Just (NodeSchema "StrOutputParserOutput")) Nothing)
    let idStep = identity
        chain = sequenceGraph "chain" (runnableSequence (idStep :| [idStep, idStep]))
    Map.keys (graphNodes chain) `shouldBe` ["chain_1", "chain_2", "chain_3"]
    graphEdges chain `shouldBe`
      [ Edge "chain_1" "chain_2" Nothing False
      , Edge "chain_2" "chain_3" Nothing False
      ]
    let par = parallelGraph [("mul_2", idStep), ("mul_5", idStep)]
        pin = "Parallel<mul_2,mul_5>Input"
        pout = "Parallel<mul_2,mul_5>Output"
    Map.keys (graphNodes par) `shouldBe` [pin, pout, "mul_2", "mul_5"]
    graphEdges par `shouldBe`
      [ Edge pin "mul_2" Nothing False
      , Edge pin "mul_5" Nothing False
      , Edge "mul_2" pout Nothing False
      , Edge "mul_5" pout Nothing False
      ]

-- | A graph of bare nodes and unlabelled, unconditional edges.
mkGraph :: [Text] -> [(Text, Text)] -> Graph
mkGraph ids es = emptyGraph
  { graphNodes = Map.fromList [(i, Node i i Nothing Nothing) | i <- ids]
  , graphEdges = [Edge s t Nothing False | (s, t) <- es]
  }

-- | @__start__ -> ask_question -> answer_question -> __end__@ with two conditional
-- edges out of @answer_question@.
askGraph :: Graph
askGraph = (mkGraph ["__start__", "ask_question", "answer_question", "__end__"]
  [("__start__", "ask_question"), ("ask_question", "answer_question"), ("answer_question", "__end__")])
  { graphEdges =
      [ Edge "__start__" "ask_question" Nothing False
      , Edge "ask_question" "answer_question" Nothing False
      , Edge "answer_question" "__end__" Nothing False
      , Edge "answer_question" "ask_question" Nothing True
      , Edge "answer_question" "__end__" Nothing True
      ]
  }
