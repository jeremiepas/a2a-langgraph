-- | Tests for the ASCII graph rendering, against the snapshots of
-- @tests/unit_tests/runnables/__snapshots__/test_graph.ambr@.
module LangChain.Core.Runnables.AsciiSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (Positive (..), property, (===))

import LangChain.Core.Runnables.Graph.Ascii (drawAscii)
import LangChain.Core.Runnables.Graph.Types (Edge (..), Graph (..), Node (..))

-- | A node with no data and no metadata.
mkNode :: Text -> Node
mkNode n = Node {nodeId = n, nodeName = n, nodeData = Nothing, nodeMetadata = Nothing}

-- | A graph from node names and edges.
mkGraph :: [Text] -> [Edge] -> Graph
mkGraph names = Graph (Map.fromList [(n, mkNode n) | n <- names])

-- | A chain of the given nodes, in order.
chain :: [Text] -> Graph
chain names = mkGraph names [Edge s t Nothing False | (s, t) <- zip names (drop 1 names)]

-- | The graph of the @StrOutputParser@ runnable.
parserGraph :: Graph
parserGraph = chain ["StrOutputParserInput", "StrOutputParser", "StrOutputParserOutput"]

-- | The graph of @prompt | fake_llm | list_parser@ in @test_graph_sequence@.
sequenceGraph' :: Graph
sequenceGraph' =
  chain
    [ "PromptInput"
    , "PromptTemplate"
    , "FakeListLLM"
    , "CommaSeparatedListOutputParser"
    , "CommaSeparatedListOutputParserOutput"
    ]

spec :: Spec
spec = describe "drawAscii" $ do
  it "draws the test_graph_sequence[ascii] snapshot exactly" $
    T.lines (drawAscii sequenceGraph')
      `shouldBe` [ "            +-------------+              "
                 , "            | PromptInput |              "
                 , "            +-------------+              "
                 , "                    *                    "
                 , "                    *                    "
                 , "                    *                    "
                 , "           +----------------+            "
                 , "           | PromptTemplate |            "
                 , "           +----------------+            "
                 , "                    *                    "
                 , "                    *                    "
                 , "                    *                    "
                 , "            +-------------+              "
                 , "            | FakeListLLM |              "
                 , "            +-------------+              "
                 , "                    *                    "
                 , "                    *                    "
                 , "                    *                    "
                 , "   +--------------------------------+    "
                 , "   | CommaSeparatedListOutputParser |    "
                 , "   +--------------------------------+    "
                 , "                    *                    "
                 , "                    *                    "
                 , "                    *                    "
                 , "+--------------------------------------+ "
                 , "| CommaSeparatedListOutputParserOutput | "
                 , "+--------------------------------------+ "
                 ]
  it "draws StrOutputParserInput, StrOutputParser and StrOutputParserOutput as three-line boxes with three * rows between them, as the test_graph_single_runnable[ascii] snapshot" $
    T.lines (drawAscii parserGraph)
      `shouldBe` [ "+----------------------+   "
                 , "| StrOutputParserInput |   "
                 , "+----------------------+   "
                 , "            *              "
                 , "            *              "
                 , "            *              "
                 , "   +-----------------+     "
                 , "   | StrOutputParser |     "
                 , "   +-----------------+     "
                 , "            *              "
                 , "            *              "
                 , "            *              "
                 , "+-----------------------+  "
                 , "| StrOutputParserOutput |  "
                 , "+-----------------------+  "
                 ]
  it "draws a conditional edge with . instead of *" $
    T.lines (drawAscii (mkGraph ["a", "b"] [Edge "a" "b" Nothing True]))
      `shouldBe` [ "+---+  "
                 , "| a |  "
                 , "+---+  "
                 , "  .    "
                 , "  .    "
                 , "  .    "
                 , "+---+  "
                 , "| b |  "
                 , "+---+  "
                 ]
  it "pads the canvas of any chain to a rectangle of six rows per node minus three" $
    property $ \(Positive (size :: Int)) ->
      let names = [T.pack ("node" <> replicate (i `mod` 7) 'x' <> show i) | i <- [1 .. size]]
          rows = T.lines (drawAscii (chain names))
       in (length rows, length (filter ((/= T.length (head' rows)) . T.length) rows))
            === (6 * size - 3, 0)
  where
    head' = \case
      first : _ -> first
      [] -> T.empty
