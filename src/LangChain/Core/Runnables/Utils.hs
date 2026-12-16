-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The value helpers of the runnable layer.
--
-- Holds 'addValues', which adds two values the way Python's @AddableDict@ adds
-- them: objects merge key by key, a key absent from the left or whose left value
-- is null takes the right value, a null right value keeps the left, and the
-- shared values are added recursively; numbers, strings and arrays add directly;
-- any other pair fails with 'IncompatibleChunks'. 'AddChunks' is the chunk @+@
-- of a typed runnable: the default transform of
-- "LangChain.Core.Runnables.Base" accumulates its input chunks with it, and a
-- generator accumulates its output chunks with it. 'indentLinesAfterFirst' indents the lines of a text after
-- the first one with as many spaces as the prefix has characters, and
-- 'nodeNameFrom' gives the name of a node from its identifier: the part after
-- the last colon, the way Python's graph rendering does.
module LangChain.Core.Runnables.Utils
  ( addValues
  , AddChunks (..)
  , accumulateChunks
  , indentLinesAfterFirst
  , nodeNameFrom
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.List as List
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromMaybe)
import Data.Text (Text, splitOn)
import qualified Data.Text as T
import LangChain.Core.Runnables.Types (RunnablesError (..))

-- | The chunk @+@ of a type, following the @+@ that Python's
-- @_ChunkAccumulator@ applies to the chunks of a stream.
--
-- 'addChunks' adds a chunk to an accumulator, or answers 'Nothing' when the
-- two cannot be added; the accumulation then keeps the later chunk. The
-- default instance method adds nothing, so a type without a @+@ keeps the
-- last chunk of a stream.
class AddChunks a where
  -- | Add a chunk to an accumulator, or 'Nothing' when they cannot be added.
  addChunks :: a -> a -> Maybe a
  addChunks _ _ = Nothing

-- | Values add with 'addValues'.
instance AddChunks Value where
  addChunks left right = either (const Nothing) Just (addValues left right)

-- | Texts concatenate.
instance AddChunks Text where
  addChunks left right = Just (left <> right)

-- | Integers add.
instance AddChunks Int where
  addChunks left right = Just (left + right)

-- | Integers add.
instance AddChunks Integer where
  addChunks left right = Just (left + right)

-- | Doubles add.
instance AddChunks Double where
  addChunks left right = Just (left + right)

-- | Booleans do not add: a stream of booleans keeps its last one.
instance AddChunks Bool

-- | Lists concatenate.
instance AddChunks [a] where
  addChunks left right = Just (left <> right)

-- | Accumulate chunks from left to right with 'addChunks', keeping the later
-- chunk when two chunks cannot be added. No chunk gives 'Nothing'.
accumulateChunks :: AddChunks a => [a] -> Maybe a
accumulateChunks = List.foldl' step Nothing
  where
    step Nothing chunk = Just chunk
    step (Just acc) chunk = Just (fromMaybe chunk (addChunks acc chunk))

-- | Add two values, the way Python's @AddableDict@ adds them.
--
-- The left value is the accumulator and the right value is the chunk to merge
-- into it. Objects merge key by key: a key absent from the left, or whose left
-- value is null, takes the right value; a null right value keeps the left;
-- otherwise the two values are added recursively and a failure propagates.
-- Numbers, strings and arrays add directly. Any other pair of values fails
-- with 'IncompatibleChunks' naming the kinds of both values.
addValues :: Value -> Value -> Either RunnablesError Value
addValues left right =
  case (left, right) of
    (Object l, Object r) -> fmap Object (mergeObjects l r)
    (Number l, Number r) -> Right (Number (l + r))
    (String l, String r) -> Right (String (l <> r))
    (Array l, Array r) -> Right (Array (l <> r))
    _ -> Left (IncompatibleChunks (incompatibleMsg left right))

-- | Merge two objects into one, following the per-key rules of Python's
-- 'AddableDict.__add__': the keys of the left object are copied, then the keys
-- of the right object are folded in, and a value that cannot be added fails.
mergeObjects :: KeyMap Value -> KeyMap Value -> Either RunnablesError (KeyMap Value)
mergeObjects l r = List.foldl' step (Right l) (KeyMap.toList r)
  where
    step :: Either RunnablesError (KeyMap Value) -> (Key, Value) -> Either RunnablesError (KeyMap Value)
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
                  Left _ -> Left (IncompatibleChunks (incompatibleKeyMsg (Key.toText k) lv v))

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
