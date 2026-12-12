-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The value helpers of the runnable layer.
--
-- Holds 'addValues', which adds two values the way Python's @AddableDict@ adds
-- them: objects merge key by key, a key absent from the left or whose left value
-- is null takes the right value, a null right value keeps the left, and the
-- shared values are added recursively; numbers, strings and arrays add directly;
-- any other pair fails with a typed error. The default
-- @runnableTransform@ of 'LangChain.Core.Runnables.Base' accumulates a stream
-- of chunks with it. 'indentLinesAfterFirst' indents the lines of a text after
-- the first one with as many spaces as the prefix has characters, and
-- 'nodeNameFrom' gives the name of a node from its identifier: the part after
-- the last colon, the way Python's graph rendering does.
module LangChain.Core.Runnables.Utils
  ( addValues
  , indentLinesAfterFirst
  , nodeNameFrom
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text, splitOn)
import qualified Data.Text as T
import LangChain.Core.Runnables.Config (Error (..))

-- | Add two values, the way Python's @AddableDict@ adds them.
--
-- The left value is the accumulator and the right value is the chunk to merge
-- into it. Objects merge key by key: a key absent from the left, or whose left
-- value is null, takes the right value; a null right value keeps the left;
-- otherwise the two values are added recursively and a failure propagates.
-- Numbers, strings and arrays add directly. Any other pair of values fails
-- with a typed error naming the kinds of both values.
addValues :: Value -> Value -> Either Error Value
addValues left right =
  case (left, right) of
    (Object l, Object r) -> fmap Object (mergeObjects l r)
    (Number l, Number r) -> Right (Number (l + r))
    (String l, String r) -> Right (String (l <> r))
    (Array l, Array r) -> Right (Array (l <> r))
    _ -> Left (Error (incompatibleMsg left right))

-- | Merge two objects into one, following the per-key rules of Python's
-- 'AddableDict.__add__': the keys of the left object are copied, then the keys
-- of the right object are folded in, and a value that cannot be added fails.
mergeObjects :: KeyMap Value -> KeyMap Value -> Either Error (KeyMap Value)
mergeObjects l r = foldl' step (Right l) (KeyMap.toList r)
  where
    step :: Either Error (KeyMap Value) -> (Key, Value) -> Either Error (KeyMap Value)
    step acc (k, v) = case acc of
      Left err -> Left err
      Right cur ->
        case KeyMap.lookup k cur of
          Nothing -> Right (KeyMap.insert k v cur)
          Just lv ->
            case (lv, v) of
              (_, Null) -> Right cur
              (Null, _) -> Right (KeyMap.insert k v cur)
              (_, _) ->
                case addValues lv v of
                  Right summed -> Right (KeyMap.insert k summed cur)
                  Left _ -> Left (Error (incompatibleKeyMsg (Key.toText k) lv v))

-- | The name of the kind of a value, in the style of Python type names, for
-- the error messages of 'addValues'.
valueKind :: Value -> Text
valueKind Null = "None"
valueKind (Bool _) = "bool"
valueKind (Number _) = "number"
valueKind (String _) = "string"
valueKind (Array _) = "array"
valueKind (Object _) = "object"

-- | The error message for two values that cannot be added.
incompatibleMsg :: Value -> Value -> Text
incompatibleMsg left right =
  "Cannot add incompatible types: '" <> valueKind left <> "' and '" <> valueKind right <> "'."

-- | The error message for an object key whose values cannot be added.
incompatibleKeyMsg :: Text -> Value -> Value -> Text
incompatibleKeyMsg k left right =
  "Cannot add incompatible types for key \"" <> k <> "\": '" <> valueKind left <> "' and '" <> valueKind right <> "'."

-- | Indent every line of the text after the first one with as many spaces as
-- the prefix has characters.
--
-- Faithful port of Python's @indent_lines_after_first@: the lines of the text
-- are joined back with newlines after prefixing every line after the first one
-- with spaces whose number matches the length of the prefix. As in Python's
-- @splitlines@, a trailing newline does not produce an extra empty line.
indentLinesAfterFirst :: Text -> Text -> Text
indentLinesAfterFirst text prefix =
  case dropTrailingBlank (splitOn "\n" text) of
    [] -> text
    (first : rest) -> T.intercalate "\n" (first : map (spaces <>) rest)
  where
    spaces = T.replicate (T.length prefix) " "

-- | The name of a node from its identifier: the part after the last colon.
--
-- Faithful port of the naming rule of Python's graph rendering
-- ('graph_mermaid.py'): the identifier of a node in a subgraph is prefixed with
-- the names of its subgraphs, separated by colons, and the name shown in the
-- graph is the part after the last colon. An identifier without a colon is its
-- own name.
nodeNameFrom :: Text -> Text
nodeNameFrom name = lastLine (splitOn ":" name)

-- | Drop a single trailing empty line, the way Python's @splitlines@ drops the
-- trailing empty line of text ending in a newline.
dropTrailingBlank :: [Text] -> [Text]
dropTrailingBlank allLines =
  case allLines of
    [] -> []
    [line] -> if line == "" then [] else [line]
    (first : rest) -> first : dropTrailingBlank rest

-- | The last element of a non-empty list; the list is always non-empty here.
lastLine :: [Text] -> Text
lastLine [] = ""
lastLine [line] = line
lastLine (_ : rest) = lastLine rest
