-- | Tests for the Mermaid graph rendering.
module LangChain.Core.Runnables.MermaidSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (Positive (..), property, (===))
import LangChain.Core.Runnables.Graph.Types (Graph (..))

import LangChain.Core.Runnables.Graph.Mermaid
  ( drawMermaidGraph
  , MermaidOptions (..)
  , defaultMermaidOptions
  , drawMermaid
  )
import LangChain.Core.Runnables.Graph.Types (Edge (..), Node (..))

-- | A node with no data and no metadata.
mkNode :: Text -> Text -> Node
mkNode i n = Node {nodeId = i, nodeName = n, nodeData = Nothing, nodeMetadata = Nothing}

-- | The graph of the @StrOutputParser@ runnable: input schema, runnable, output schema.
parserNodes :: [Node]
parserNodes =
  [ mkNode "StrOutputParserInput" "StrOutputParserInput"
  , mkNode "StrOutputParser" "StrOutputParser"
  , mkNode "StrOutputParserOutput" "StrOutputParserOutput"
  ]

-- | The two edges of the @StrOutputParser@ graph.
parserEdges :: [Edge]
parserEdges =
  [ Edge "StrOutputParserInput" "StrOutputParser" Nothing False
  , Edge "StrOutputParser" "StrOutputParserOutput" Nothing False
  ]

-- | Options naming the first and last node of the parser graph.
parserOptions :: MermaidOptions
parserOptions = defaultMermaidOptions
  { moFirstNode = Just "StrOutputParserInput"
  , moLastNode = Just "StrOutputParserOutput"
  }

-- | Unwrap a successful drawing.
right :: Either Text Text -> Text
right = either (error . T.unpack) id

-- | The tests of the Mermaid graph rendering.
spec :: Spec
spec = describe "drawMermaid" $ do
  it "exports the StrOutputParser graph with the linear frontmatter, first and last shapes and three classDef lines" $
    right (drawMermaid parserOptions parserNodes parserEdges)
      `shouldBe` T.unlines
        [ "---"
        , "config:"
        , "  flowchart:"
        , "    curve: linear"
        , "---"
        , "graph TD;"
        , "\tStrOutputParserInput([StrOutputParserInput]):::first"
        , "\tStrOutputParser(StrOutputParser)"
        , "\tStrOutputParserOutput([StrOutputParserOutput]):::last"
        , "\tStrOutputParserInput --> StrOutputParser;"
        , "\tStrOutputParser --> StrOutputParserOutput;"
        , "\tclassDef default fill:#f2f0ff,line-height:1.2"
        , "\tclassDef first fill-opacity:0"
        , "\tclassDef last fill:#bfb6fc"
        ]

  it "exports without styles as graph TD; with edge lines only" $
    right (drawMermaid parserOptions {moWithStyles = False} parserNodes parserEdges)
      `shouldBe` T.unlines
        [ "graph TD;"
        , "\tStrOutputParserInput --> StrOutputParser;"
        , "\tStrOutputParser --> StrOutputParserOutput;"
        ]

  it "writes source -. &nbsp;route&nbsp; .-> target; for a conditional labeled edge" $
    right
      ( drawMermaid
          defaultMermaidOptions {moWithStyles = False}
          [mkNode "source" "source", mkNode "target" "target"]
          [Edge "source" "target" (Just "route") True]
      )
      `shouldBe` "graph TD;\n\tsource -. &nbsp;route&nbsp; .-> target;\n"

  it "escapes the special-character label with #quot;, #91;, #93;, #40;, #41;, #123;, #125;, #60;, #62;, #35; and #124;" $ do
    let out =
          right
            ( drawMermaid
                defaultMermaidOptions
                [mkNode "n" "say \"hi\" [x] (y) {z} <b> #1 str | None"]
                []
            )
    out `shouldSatisfy` T.isInfixOf "n(say #quot;hi#quot; #91;x#93; #40;y#41; #123;z#125; #60;b#62; #35;1 str #124; None)"

  it "puts sub:meow in a subgraph sub containing meow(meow)" $ do
    let out =
          right
            ( drawMermaid
                defaultMermaidOptions
                [mkNode "sub:meow" "meow", mkNode "sub:woof" "woof"]
                [Edge "sub:meow" "sub:woof" Nothing False]
            )
    out `shouldSatisfy` T.isInfixOf "\tsubgraph sub\n\tsub\\3ameow(meow)\n"
    out `shouldSatisfy` T.isInfixOf "\tend\n"

  it "wraps a name that starts and ends with * or _ in <p>...</p>" $
    right (drawMermaid defaultMermaidOptions [mkNode "a" "*bold*"] [])
      `shouldSatisfy` T.isInfixOf "a(<p>*bold*</p>)"

  it "appends metadata as <hr/><small><em>key = value</em></small> lines and omits non-scalar entries" $ do
    let meta =
          Map.fromList
            [ ("k" :: Text, String "v")
            , ("list", toJSON ["a", "b" :: Text])
            , ("obj", toJSON (Map.fromList [("x" :: Text, 1 :: Int)]))
            ]
        out = right (drawMermaid defaultMermaidOptions [(mkNode "a" "a") {nodeMetadata = Just meta}] [])
    out `shouldSatisfy` T.isInfixOf "a(a<hr/><small><em>k = v\nlist = a, b</em></small>)"
    out `shouldSatisfy` (not . T.isInfixOf "obj")

  it "renders the tools, agent and sub metadata labels, a set as a sorted array, omitting non-scalars" $ do
    let subAgent = toJSON (Map.fromList [("description" :: Text, "b" :: Text)])
        subAgents = toJSON (Map.fromList [("a" :: Text, subAgent)])
        toolsMeta =
          Map.fromList
            [ ("__tools" :: Text, toJSON ["search", "lookup" :: Text])
            -- A set of scalars; Aeson has no set type, so the elements are given
            -- as an already-sorted array.
            , ("tags", toJSON ["a", "b", "c" :: Text])
            , ("__subagents", toJSON (Map.fromList [("a" :: Text, "b" :: Text)]))
            ]
        agentMeta =
          Map.fromList
            [ ("note" :: Text, String "say \"hi\" [x] (y) {z} <b> #1 str | None") ]
        subMeta =
          Map.fromList
            [ ("__subagents", subAgents)
            , ("nested", toJSON [[1 :: Int]])
            ]
        nodes =
          [ (mkNode "__start__" "__start__")
          , (mkNode "tools" "tools") {nodeMetadata = Just toolsMeta}
          , (mkNode "agent" "agent") {nodeMetadata = Just agentMeta}
          , (mkNode "sub" "sub") {nodeMetadata = Just subMeta}
          , (mkNode "__end__" "__end__")
          ]
        edges =
          [ Edge "__start__" "agent" Nothing False
          , Edge "agent" "tools" Nothing False
          , Edge "tools" "sub" Nothing False
          , Edge "sub" "__end__" Nothing False
          ]
        out = right (drawMermaid defaultMermaidOptions nodes edges)
    out `shouldSatisfy` T.isInfixOf "\ttools(tools<hr/><small><em>__tools = search, lookup\ntags = a, b, c</em></small>)\n"
    out `shouldSatisfy` T.isInfixOf "\tagent(agent<hr/><small><em>note = say #quot;hi#quot; #91;x#93; #40;y#41; #123;z#125; #60;b#62; #35;1 str #124; None</em></small>)\n"
    out `shouldSatisfy` T.isInfixOf "\tsub(sub)\n"
    out `shouldSatisfy` (not . T.isInfixOf "__subagents")

  it "cuts a label longer than nine words with &nbsp<br>&nbsp;" $
    right
      ( drawMermaid
          defaultMermaidOptions {moWithStyles = False}
          []
          [Edge "a" "b" (Just "one two three four five six seven eight nine ten") False]
      )
      `shouldBe` "graph TD;\n\ta -- &nbsp;one two three four five six seven eight nine&nbsp<br>&nbsp" <> "ten&nbsp; --> b;\n"

  it "refuses a repeated subgraph name" $
    drawMermaid
      defaultMermaidOptions {moWithStyles = False}
      []
      [ Edge "a:p" "a:q" Nothing False
      , Edge "a:sub:x" "a:sub:y" Nothing False
      , Edge "b:p" "b:q" Nothing False
      , Edge "b:sub:x" "b:sub:y" Nothing False
      ]
      `shouldSatisfy` either (T.isInfixOf "Found duplicate subgraph 'sub'") (const False)
  it "writes one edge line per edge of any chain" $
    property $ \(Positive (size :: Int)) ->
      let ids = [T.pack ("n" <> show i) | i <- [1 .. size + 1]]
          graph = Graph (Map.fromList [(i, Node i i Nothing Nothing) | i <- ids]) [Edge s t Nothing False | (s, t) <- zip ids (drop 1 ids)]
       in fmap (length . filter (T.isInfixOf " --> ") . T.lines) (drawMermaidGraph defaultMermaidOptions graph) === Right size
