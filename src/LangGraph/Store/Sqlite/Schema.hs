-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The SQLite schema: the store and vector migrations, the whole-label
-- namespace matching, and the SQL fragments a filter and a listing compile to.
module LangGraph.Store.Sqlite.Schema
  ( filterToSql
  , validFilterKey
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Char (isAsciiLower, isAsciiUpper)
import Database.SQLite.Simple (SQLData (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import LangGraph.Store.Base (StoreError (..))
import LangGraph.Store.Filter (FilterOperator (..))

-- | Whether a filter key is safe to interpolate into a @json_extract@ path.
--
-- A key must be non-empty and may contain only ASCII letters, digits, @_@,
-- @.@ and @-@, as the Python @_validate_filter_key@ requires.
validFilterKey :: Text -> Bool
validFilterKey key = not (Text.null key) && Text.all validKeyChar key

-- | Whether a character is allowed in a filter key.
validKeyChar :: Char -> Bool
validKeyChar character =
  isAsciiLower character
    || isAsciiUpper character
    || ('0' <= character && character <= '9')
    || character == '_'
    || character == '.'
    || character == '-'

-- | Translate one filter operator into the SQL fragment that tests it and the
-- parameters it binds.
--
-- The key is checked before the fragment is built, so a key that contains a
-- character outside letters, digits, @_@, @.@ and @-@ fails with a
-- 'StoreFilterError'. A string binds a text parameter; a number binds a real
-- parameter, and the ordering operators cast the extracted value to a real. For
-- equality and inequality a boolean is written into the fragment as @1@ or @0@
-- and a null as @IS NULL@ or @IS NOT NULL@, without a parameter, as the Python
-- SQLite store does. An array or an object binds its compact JSON text.
filterToSql :: Text -> FilterOperator -> Value -> Either StoreError (Text, [SQLData])
filterToSql key operator value
  | not (validFilterKey key) =
      Left (StoreFilterError ("invalid filter key: " <> key))
  | otherwise = Right (fragment, parameters)
  where
    path = "json_extract(value, '$." <> key <> "')"
    (fragment, parameters) = case operator of
      OpEq -> equality "=" "IS NULL"
      OpNe -> equality "!=" "IS NOT NULL"
      OpGt -> ordering ">"
      OpGte -> ordering ">="
      OpLt -> ordering "<"
      OpLte -> ordering "<="
    equality symbol nullFragment = case value of
      String text -> (path <> " " <> symbol <> " ?", [SQLText text])
      Number number -> (path <> " " <> symbol <> " ?", [SQLFloat (realToFrac number)])
      Bool True -> (path <> " " <> symbol <> " 1", [])
      Bool False -> (path <> " " <> symbol <> " 0", [])
      Null -> (path <> " " <> nullFragment, [])
      Array _ -> (path <> " " <> symbol <> " ?", [SQLText (jsonText value)])
      Object _ -> (path <> " " <> symbol <> " ?", [SQLText (jsonText value)])
    ordering symbol = case value of
      Number number ->
        ("CAST(" <> path <> " AS REAL) " <> symbol <> " ?", [SQLFloat (realToFrac number)])
      String text -> (path <> " " <> symbol <> " ?", [SQLText text])
      _ -> (path <> " " <> symbol <> " ?", [SQLText (jsonText value)])

-- | Encode a JSON value as the compact text a SQLite @json_extract@ comparison
-- binds.
jsonText :: Value -> Text
jsonText = Text.decodeUtf8 . LazyBytes.toStrict . encode
