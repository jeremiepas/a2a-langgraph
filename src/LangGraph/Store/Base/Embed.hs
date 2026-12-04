-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The embedding function wrapper, path tokenizing and text extraction at an
-- index path.
module LangGraph.Store.Base.Embed
  ( PathToken (..)
  , tokenizePath
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Store.Base (StoreError (..))
import Text.Read (readMaybe)

-- | One token of an index path, the unit 'tokenizePath' splits a path into.
data PathToken
  = -- | A field name inside an object, for a period-separated part of the path.
    PathField !Text
  | -- | An array index, including a negative index that counts from the end.
    PathIndex !Int
  | -- | The @[*]@ form, which matches every element of an array.
    PathArrayWildcard
  | -- | The @*@ form, which matches every field of an object.
    PathWildcard
  | -- | The @{a,b}@ form, a selection of several field paths.
    PathFields ![Text]
  deriving stock (Eq, Show)

-- | Split an index path into its tokens.
--
-- The path is split on periods, so @info.metadata.*@ becomes three tokens. An
-- array form @[n]@ or @[-1]@ becomes 'PathIndex', @[*]@ becomes
-- 'PathArrayWildcard' and @{a,b}@ becomes 'PathFields'. A standalone @*@
-- becomes 'PathWildcard'. The empty path and @$@ both address the whole value
-- and give no tokens.
--
-- A missing closing bracket or brace, an empty array index, a non-numeric array
-- index and an empty multi-field selection are malformed and give a
-- 'StoreEmbeddingError'. Text extraction turns such an error into no text, as
-- the Python @get_text_at_path@ does for an invalid index.
tokenizePath :: Text -> Either StoreError [PathToken]
tokenizePath path
  | Text.null path || path == "$" = Right []
  | otherwise = go (Text.unpack path) [] ""
  where
    go :: String -> [PathToken] -> String -> Either StoreError [PathToken]
    go [] tokens current = Right (reverse (finishField current tokens))
    go (character : rest) tokens current = case character of
      '.' -> go rest (finishField current tokens) ""
      '[' ->
        let tokens' = finishField current tokens
         in case break (== ']') rest of
              (contents, ']' : after) -> do
                token <- bracketToken contents
                go after (token : tokens') ""
              _ -> invalidPath ("missing closing bracket in " <> path)
      '{' ->
        let tokens' = finishField current tokens
         in case break (== '}') rest of
              (contents, '}' : after) -> do
                token <- multiFieldToken contents
                go after (token : tokens') ""
              _ -> invalidPath ("missing closing brace in " <> path)
      _ -> go rest tokens (character : current)

    -- Finish the field being accumulated, if it is non-empty. A field that is
    -- exactly a star is the wildcard, not a literal field name.
    finishField :: String -> [PathToken] -> [PathToken]
    finishField current tokens =
      case reverse current of
        "" -> tokens
        field
          | field == "*" -> PathWildcard : tokens
          | otherwise -> PathField (Text.pack field) : tokens

    bracketToken :: String -> Either StoreError PathToken
    bracketToken contents =
      let index = Text.strip (Text.pack contents)
       in if index == "*"
            then Right PathArrayWildcard
            else case readMaybe (Text.unpack index) of
              Just number -> Right (PathIndex number)
              Nothing -> invalidPath ("invalid array index " <> index <> " in " <> path)

    multiFieldToken :: String -> Either StoreError PathToken
    multiFieldToken contents =
      let fields =
            filter (not . Text.null) (map Text.strip (Text.splitOn "," (Text.pack contents)))
       in if null fields
            then invalidPath ("empty multi-field selection in " <> path)
            else Right (PathFields fields)

    invalidPath :: Text -> Either StoreError a
    invalidPath message = Left (StoreEmbeddingError ("invalid index path: " <> message))
