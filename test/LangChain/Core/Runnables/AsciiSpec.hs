-- | Tests for the ASCII graph rendering.
module LangChain.Core.Runnables.AsciiSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe)

import LangChain.Core.Runnables.Graph.Ascii (drawAscii)
import LangChain.Core.Runnables.Graph.Types (Edge (..), Graph (..), Node (..))

-- | A node with no data and no metadata.
mkNode :: Text -> Node
mkNode n = Node {nodeId = n, nodeName = n, nodeData = Nothing, nodeMetadata = Nothing}

-- | A graph from node names and edges.
mkGraph :: [Text] -> [Edge] -> Graph
mkGraph names = Graph (Map.fromList [(n, mkNode n) | n <- names])

-- | The graph of the @StrOutputParser@ runnable.
parserGraph :: Graph
parserGraph =
  mkGraph
    ["StrOutputParserInput", "StrOutputParser", "StrOutputParserOutput"]
    [ Edge "StrOutputParserInput" "StrOutputParser" Nothing False
    , Edge "StrOutputParser" "StrOutputParserOutput" Nothing False
    ]

-- | The tests of the ASCII graph rendering.
spec :: Spec
spec = describe "drawAscii" $ do
  it "draws StrOutputParserInput, StrOutputParser and StrOutputParserOutput as three-line boxes with three * rows between them" $
    T.lines (drawAscii parserGraph)
      `shouldBe` [ "+----------------------+ "
                 , "| StrOutputParserInput | "
                 , "+----------------------+ "
                 , "            *            "
                 , "            *            "
                 , "            *            "
                 , "   +-----------------+   "
                 , "   | StrOutputParser |   "
                 , "   +-----------------+   "
                 , "            *            "
                 , "            *            "
                 , "            *            "
                 , "+-----------------------+"
                 , "| StrOutputParserOutput |"
                 , "+-----------------------+"
                 ]
  it "draws a conditional edge with . instead of *" $
    T.lines (drawAscii (mkGraph ["a", "b"] [Edge "a" "b" Nothing True]))
      `shouldBe` [ "+---+"
                 , "| a |"
                 , "+---+"
                 , "  .  "
                 , "  .  "
                 , "  .  "
                 , "+---+"
                 , "| b |"
                 , "+---+"
                 ]
  it "pads the canvas to a rectangle of spaces" $ do
    let ls = T.lines (drawAscii parserGraph)
    map T.length ls `shouldBe` replicate (length ls) 25
