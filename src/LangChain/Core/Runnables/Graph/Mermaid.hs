-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The Mermaid export of a drawable graph.
--
-- Follows @draw_mermaid@ of @langchain_core/runnables/graph_mermaid.py@: the
-- frontmatter, the first and last shapes, the escaping of labels, the safe
-- identifiers, the subgraphs of prefixed identifiers, the edge labels with their
-- word wrapping and the three @classDef@ lines.
module LangChain.Core.Runnables.Graph.Mermaid
  ( MermaidOptions (..)
  , defaultMermaidOptions
  , drawMermaid
  , drawMermaidGraph
  ) where

import Control.Monad (foldM, when)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Yaml
import Numeric (showHex)

import LangChain.Core.Runnables.Graph.Types
  ( CurveStyle (..)
  , Edge (..)
  , Graph (..)
  , Node (..)
  , NodeStyles (..)
  , defaultNodeStyles
  , firstNode
  , lastNode
  )

-- | The options of 'drawMermaid'.
data MermaidOptions = MermaidOptions
  { -- | The identifier of the first node, drawn as @id([label]):::first@.
    moFirstNode :: !(Maybe Text)
  , -- | The identifier of the last node, drawn as @id([label]):::last@.
    moLastNode :: !(Maybe Text)
  , -- | Whether to write the frontmatter, the node declarations and the @classDef@ lines.
    moWithStyles :: !Bool
  , -- | The curve style of the edges.
    moCurveStyle :: !CurveStyle
  , -- | The node styles written as @classDef@ lines.
    moNodeStyles :: !NodeStyles
  , -- | The number of words after which an edge label is wrapped.
    moWrapLabelNWords :: !Int
  , -- | The caller's frontmatter, an object merged with the curve style.
    moFrontmatter :: !Value
  }
  deriving stock (Eq, Show)

-- | The defaults of @draw_mermaid@: styles on, linear curve, default node styles,
-- a wrapping length of 9 words and an empty frontmatter.
defaultMermaidOptions :: MermaidOptions
defaultMermaidOptions = MermaidOptions
  { moFirstNode = Nothing
  , moLastNode = Nothing
  , moWithStyles = True
  , moCurveStyle = CurveLinear
  , moNodeStyles = defaultNodeStyles
  , moWrapLabelNWords = 9
  , moFrontmatter = Object KM.empty
  }

-- | Draw a @Graph@, taking its first and last nodes from 'firstNode' and
-- 'lastNode' unless the options already name them. Nodes are written in
-- identifier order; use 'drawMermaid' to control the order.
drawMermaidGraph :: MermaidOptions -> Graph -> Either Text Text
drawMermaidGraph opts g =
  drawMermaid
    opts
      { moFirstNode = moFirstNode opts `orElse` fmap nodeId (firstNode g)
      , moLastNode = moLastNode opts `orElse` fmap nodeId (lastNode g)
      }
    (Map.elems (graphNodes g))
    (graphEdges g)
  where
    orElse a b = maybe b Just a

-- | Draw Mermaid text from nodes, in the order given, and edges. Fails with the
-- duplicate-subgraph message when a subgraph name is used twice.
drawMermaid :: MermaidOptions -> [Node] -> [Edge] -> Either Text Text
drawMermaid opts nodes edges = do
  (seen1, top) <- addSubgraph Set.empty (fromMaybe [] (lookup "" edgeGroups)) ""
  (seen2, rest) <- foldM remaining (seen1, "") [g | g@(p, _) <- edgeGroups, not (T.null p), not (hasColon p)]
  let empties = if withStyles then emptySubgraphs seen2 else ""
      styles = if withStyles then stylesText (moNodeStyles opts) else ""
  pure (header <> regularText <> top <> rest <> empties <> styles)
  where
    withStyles = moWithStyles opts
    hasColon = T.isInfixOf ":"

    header
      | withStyles = "---\n" <> frontmatterText opts <> "---\ngraph TD;\n"
      | otherwise = "graph TD;\n"

    regularText
      | withStyles = T.concat [renderNode n | n <- nodes, not (hasColon (nodeId n))]
      | otherwise = ""

    subgraphNodes = groupOrdered [(prefixOf (nodeId n), n) | n <- nodes, hasColon (nodeId n)]
    prefixOf key = T.dropEnd 1 (fst (T.breakOnEnd ":" key))

    edgeGroups = groupOrdered [(commonPrefix e, e) | e <- edges]
    commonPrefix e =
      T.intercalate ":"
        [ s
        | (s, t) <- zip (T.splitOn ":" (edgeSource e)) (T.splitOn ":" (edgeTarget e))
        , s == t
        ]

    renderNode n =
      let key = nodeId n
          name = snd (T.breakOnEnd ":" (nodeName n))
          escaped = escapeMermaidLabel name
          label
            | startsAndEndsSpecial name = "<p>" <> escaped <> "</p>"
            | otherwise = escaped
          metaLines = metadataLines (fromMaybe Map.empty (nodeMetadata n))
          label'
            | null metaLines = label
            | otherwise = label <> "<hr/><small><em>" <> T.intercalate "\n" metaLines <> "</em></small>"
          shape
            | Just key == moLastNode opts = toSafeId key <> "([" <> label' <> "]):::last"
            | Just key == moFirstNode opts = toSafeId key <> "([" <> label' <> "]):::first"
            | otherwise = toSafeId key <> "(" <> label' <> ")"
       in "\t" <> shape <> "\n"

    edgeLine e =
      let arrow = case edgeLabel e of
            Nothing -> if edgeConditional e then " -.-> " else " --> "
            Just l ->
              let l' = wrapLabel (moWrapLabelNWords opts) l
               in if edgeConditional e
                    then " -. &nbsp;" <> l' <> "&nbsp; .-> "
                    else " -- &nbsp;" <> l' <> "&nbsp; --> "
       in "\t" <> toSafeId (edgeSource e) <> arrow <> toSafeId (edgeTarget e) <> ";\n"

    addSubgraph seen es prefix = do
      let selfLoop = case es of
            [e] -> edgeSource e == edgeTarget e
            _ -> False
          opens = not (T.null prefix) && not selfLoop
          name = snd (T.breakOnEnd ":" prefix)
      (seen1, open) <-
        if opens
          then do
            when (Set.member name seen) $
              Left
                ( "Found duplicate subgraph '" <> name <> "' -- this likely means that "
                    <> "you're reusing a subgraph node with the same name. "
                    <> "Please adjust your graph to have subgraph nodes with unique names."
                )
            let inner
                  | withStyles = T.concat (map renderNode (fromMaybe [] (lookup prefix subgraphNodes)))
                  | otherwise = ""
            pure (Set.insert name seen, "\tsubgraph " <> name <> "\n" <> inner)
          else pure (seen, "")
      (seen2, nested) <-
        foldM
          ( \(s, acc) (nested', es') ->
              if not ((prefix <> ":") `T.isPrefixOf` nested')
                || nested' == prefix
                || hasColon (T.drop (T.length prefix + 1) nested')
                then pure (s, acc)
                else do
                  (s', t) <- addSubgraph s es' nested'
                  pure (s', acc <> t)
          )
          (seen1, "")
          edgeGroups
      pure (seen2, open <> T.concat (map edgeLine es) <> nested <> (if opens then "\tend\n" else ""))

    remaining (s, acc) (p, es) = do
      (s', t) <- addSubgraph s es p
      pure (Set.insert p s', acc <> t)

    emptySubgraphs seen =
      snd $
        List.foldl'
          ( \(s, acc) (p, ns) ->
              if hasColon p || Set.member p s
                then (s, acc)
                else
                  ( Set.insert p s
                  , acc <> "\tsubgraph " <> p <> "\n" <> T.concat (map renderNode ns) <> "\tend\n"
                  )
          )
          (seen, "")
          subgraphNodes

-- | The YAML frontmatter body: the caller's object with @config.flowchart.curve@ set.
frontmatterText :: MermaidOptions -> Text
frontmatterText opts =
  TE.decodeUtf8 (Yaml.encode (Object (KM.insert "config" (Object config) original)))
  where
    original = case moFrontmatter opts of
      Object o -> o
      _ -> KM.empty
    objectAt k o = case KM.lookup k o of
      Just (Object x) -> x
      _ -> KM.empty
    originalConfig = objectAt "config" original
    flowchart = KM.insert "curve" (String (curveName (moCurveStyle opts))) (objectAt "flowchart" originalConfig)
    config = KM.insert "flowchart" (Object flowchart) originalConfig

-- | The Mermaid name of a curve style.
curveName :: CurveStyle -> Text
curveName = \case
  CurveBasis -> "basis"
  CurveBumpX -> "bumpX"
  CurveBumpY -> "bumpY"
  CurveCardinal -> "cardinal"
  CurveCatmullRom -> "catmullRom"
  CurveLinear -> "linear"
  CurveMonotoneX -> "monotoneX"
  CurveMonotoneY -> "monotoneY"
  CurveNatural -> "natural"
  CurveStep -> "step"
  CurveStepAfter -> "stepAfter"
  CurveStepBefore -> "stepBefore"

-- | The three @classDef@ lines, in the order default, first, last.
stylesText :: NodeStyles -> Text
stylesText s =
  T.concat
    [ "\tclassDef " <> cls <> " " <> style <> "\n"
    | (cls, style) <-
        [ ("default", nodeStyleDefault s)
        , ("first", nodeStyleFirst s)
        , ("last", nodeStyleLast s)
        ]
    ]

-- | Whether a name starts and ends with one of @*@, @_@ or the backtick.
startsAndEndsSpecial :: Text -> Bool
startsAndEndsSpecial t = case (T.uncons t, T.unsnoc t) of
  (Just (a, _), Just (_, b)) -> isSpecial a && isSpecial b
  _ -> False
  where
    isSpecial c = c `elem` ("*_`" :: String)

-- | Escape a label with the Mermaid entity of each special character.
escapeMermaidLabel :: Text -> Text
escapeMermaidLabel = T.concatMap esc
  where
    esc = \case
      '#' -> "#35;"
      '[' -> "#91;"
      ']' -> "#93;"
      '(' -> "#40;"
      ')' -> "#41;"
      '{' -> "#123;"
      '}' -> "#125;"
      '"' -> "#quot;"
      '<' -> "#60;"
      '>' -> "#62;"
      '|' -> "#124;"
      c -> T.singleton c

-- | Write each identifier character outside @A-Z a-z 0-9 _ -@ as a backslash
-- and its lowercase hexadecimal code point.
toSafeId :: Text -> Text
toSafeId = T.concatMap f
  where
    f c
      | isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-' = T.singleton c
      | otherwise = T.pack ('\\' : showHex (ord c) "")

-- | The metadata lines of a node: one escaped @key = value@ per scalar entry or
-- array of scalars, one per line, in map order.
metadataLines :: Map.Map Text Value -> [Text]
metadataLines m =
  [ escapeMermaidLabel (k <> " = " <> v')
  | (k, v) <- Map.toList m
  , Just v' <- [metadataValue v]
  ]

-- | The text of a scalar or of an array of scalars; 'Nothing' for anything else.
-- Arrays are joined with @", "@ in their order; a set of scalars is represented as
-- an already-sorted array, since Aeson has no set type.
metadataValue :: Value -> Maybe Text
metadataValue v = case scalar v of
  Just t -> Just t
  Nothing -> case v of
    Array xs -> T.intercalate ", " <$> traverse scalar (foldr (:) [] xs)
    _ -> Nothing
  where
    scalar = \case
      String t -> Just t
      Bool b -> Just (if b then "True" else "False")
      Number n ->
        Just
          ( if denominator (toRational n) == 1
              then T.pack (show (truncate n :: Integer))
              else T.pack (show (realToFrac n :: Double))
          )
      _ -> Nothing

-- | Cut a label every @n@ words, joined with @&nbsp\<br\>&nbsp@, when it is longer.
wrapLabel :: Int -> Text -> Text
wrapLabel n label
  | n > 0 && length ws > n = T.intercalate "&nbsp<br>&nbsp" (map T.unwords (chunks ws))
  | otherwise = label
  where
    ws = T.words label
    chunks [] = []
    chunks xs = let (a, b) = splitAt n xs in a : chunks b

-- | Group values by key, keeping the order of the first appearance of each key.
groupOrdered :: Eq k => [(k, v)] -> [(k, [v])]
groupOrdered = List.foldl' step []
  where
    step acc (k, v)
      | any ((== k) . fst) acc = [if k' == k then (k', vs ++ [v]) else (k', vs) | (k', vs) <- acc]
      | otherwise = acc ++ [(k, [v])]
