-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The ASCII export of a drawable graph.
--
-- Follows @draw_ascii@ of @langchain_core/runnables/graph_ascii.py@: every node
-- is a box three lines high, an unconditional edge is drawn with @*@ and a
-- conditional edge with @.@, boxes are drawn over the edges, and the drawing is a
-- rectangular canvas of single characters padded with spaces. The layered layout
-- is a longest-path layering written without @grandalf@: each layer is a row of
-- boxes two columns apart centred on one axis, and the canvas width and the box
-- positions follow Python's formulas (rounding half to even). For a chain this
-- reproduces the Python drawing of @test_graph_sequence[ascii]@ exactly; where
-- @grandalf@ shifts a box off the axis, as for the middle box of
-- @test_graph_single_runnable[ascii]@, the drawing differs by one column, and
-- the placement of several nodes within a layer may differ as well.
module LangChain.Core.Runnables.Graph.Ascii
  ( drawAscii
  ) where

import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import LangChain.Core.Runnables.Graph.Types
  ( Edge (..)
  , Graph (..)
  , Node (..)
  )

-- | The position of a box: left column, top row, width and the column its
-- edges leave from and arrive at.
data Box = Box
  { _boxLeft :: !Int
  , boxTop :: !Int
  , _boxWidth :: !Int
  , boxCentre :: !Int
  }

-- | Half of a doubled coordinate, rounded half to even like Python's @round@.
roundHalf :: Int -> Int
roundHalf doubled = round (fromIntegral doubled / 2 :: Double)

-- | The floor of half of a doubled coordinate.
floorHalf :: Int -> Int
floorHalf doubled = doubled `div` 2

-- | The ceiling of half of a doubled coordinate.
ceilingHalf :: Int -> Int
ceilingHalf doubled = negate (negate doubled `div` 2)

-- | Draw a graph as ASCII art: one three-line box per node, placed by a layered
-- layout, joined by @*@ edges (@.@ when conditional), on a rectangular canvas
-- padded with spaces. Lines are joined with a newline and there is no trailing
-- newline. An empty graph gives an empty text.
drawAscii :: Graph -> Text
drawAscii g
  | Map.null (graphNodes g) = T.empty
  | otherwise = T.intercalate "\n" [T.pack [cell r c | c <- [0 .. width - 1]] | r <- [0 .. height - 1]]
  where
    nodes = Map.elems (graphNodes g)
    layers = layerOf g
    groups :: Map Int [Node]
    groups = Map.fromListWith (flip (++)) [(Map.findWithDefault 0 (nodeId n) layers, [n]) | n <- nodes]
    nameWidth n = T.length (nodeName n) + 4
    -- Every layer is a row of boxes two columns apart, centred on the column
    -- zero. The coordinates are doubled so a half column stays an integer.
    rowWidth ns = sum (map nameWidth ns) + 2 * (length ns - 1)
    doubledLefts :: [(Text, Int, Int)]
    doubledLefts =
      [ (nodeId n, layer, left2)
      | (layer, ns) <- Map.toList groups
      , (n, left2) <- zip ns (scanl (\x n -> x + 2 * (nameWidth n + 2)) (negate (rowWidth ns)) ns)
      ]
    widthOf i = maybe 0 nameWidth (Map.lookup i (graphNodes g))
    minX2 = minimum [left2 | (_, _, left2) <- doubledLefts]
    maxX2 = maximum [left2 + 2 * widthOf i | (i, _, left2) <- doubledLefts]
    -- Python's canvas: the columns from the floor of the leftmost edge to the
    -- ceiling of the rightmost one, plus one; positions are rounded half to
    -- even, as Python's round does.
    width = ceilingHalf maxX2 - floorHalf minX2 + 1
    height = 6 * (maximum (Map.keys groups) + 1) - 3
    boxes :: Map Text Box
    boxes = Map.fromList
      [ (i, Box (roundHalf (left2 - minX2)) (6 * layer) (widthOf i) (roundHalf (left2 + widthOf i - minX2)))
      | (i, layer, left2) <- doubledLefts
      ]
    canvas :: Map (Int, Int) Char
    canvas = Map.union (Map.fromList boxCells) (Map.fromList edgeCells)
    boxCells = concat [boxChars n b | n <- nodes, Just b <- [Map.lookup (nodeId n) boxes]]
    edgeCells = concatMap (edgeChars boxes) (graphEdges g)
    cell r c = Map.findWithDefault ' ' (r, c) canvas

-- | The cells of the box of a node.
boxChars :: Node -> Box -> [((Int, Int), Char)]
boxChars n (Box left top w _) =
  [((top, left + i), ch) | (i, ch) <- zip [0 ..] border]
    ++ [((top + 1, left + i), ch) | (i, ch) <- zip [0 ..] ("| " ++ T.unpack (nodeName n) ++ " |")]
    ++ [((top + 2, left + i), ch) | (i, ch) <- zip [0 ..] border]
  where
    border = "+" ++ replicate (w - 2) '-' ++ "+"

-- | The cells of an edge: a line from under the upper box to above the lower
-- one, one cell per row.
edgeChars :: Map Text Box -> Edge -> [((Int, Int), Char)]
edgeChars boxes e = case (Map.lookup (edgeSource e) boxes, Map.lookup (edgeTarget e) boxes) of
  (Just a, Just b)
    | edgeSource e /= edgeTarget e ->
        let (up, down) = if boxTop a <= boxTop b then (a, b) else (b, a)
            r0 = boxTop up + 3
            r1 = boxTop down - 1
            xs = boxCentre up
            xt = boxCentre down
            ch = if edgeConditional e then '.' else '*'
            colAt r
              | r1 == r0 = xs
              | otherwise = xs + ((xt - xs) * (r - r0)) `quot` (r1 - r0)
         in [((r, colAt r), ch) | r <- [r0 .. r1]]
  _ -> []

-- | The layer of every node: the longest path from a node without incoming
-- edge, once the edges that close a cycle are ignored.
layerOf :: Graph -> Map Text Int
layerOf g = layers
  where
    ids = Map.keys (graphNodes g)
    pairs = [(edgeSource e, edgeTarget e) | e <- graphEdges g, edgeSource e /= edgeTarget e, Map.member (edgeSource e) (graphNodes g), Map.member (edgeTarget e) (graphNodes g)]
    children = Map.fromListWith (flip (++)) [(s, [t]) | (s, t) <- pairs]
    targets = Set.fromList (map snd pairs)
    roots = [i | i <- ids, i `Set.notMember` targets] ++ ids
    back = snd (foldl (\st r -> visit Set.empty st r) (Set.empty, Set.empty) roots)
    visit stack st@(done, bs) n
      | n `Set.member` done = st
      | otherwise =
          let stack' = Set.insert n stack
              step (d, b) c
                | c `Set.member` stack' = (d, Set.insert (n, c) b)
                | c `Set.member` d = (d, b)
                | otherwise = visit stack' (d, b) c
              (done', bs') = foldl step (done, bs) (Map.findWithDefault [] n children)
           in (Set.insert n done', bs')
    dag = [p | p <- pairs, p `Set.notMember` back]
    preds = Map.fromListWith (++) [(t, [s]) | (s, t) <- dag]
    layers = Map.fromList [(i, depth i) | i <- ids]
    depth i = maximum (0 : [Map.findWithDefault 0 p layers + 1 | p <- Map.findWithDefault [] i preds])
