-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The SQLite schema: the store and vector migrations, the whole-label
-- namespace matching, and the SQL fragments a filter and a listing compile to.
module LangGraph.Store.Sqlite.Schema
  ( storeMigrations
  , vectorMigrations
  , namespaceToText
  , namespaceFromText
  , formatTimestamp
  , parseTimestamp
  , resolvePutTTL
  , expiryFromTTL
  , escapeGlobLiteral
  , namespacePrefixCondition
  , namespaceMatchPattern
  , namespaceMatchesCondition
  , filterToSql
  , filterToCondition
  , validFilterKey
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Char (isAsciiLower, isAsciiUpper)
import Database.SQLite.Simple (SQLData (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import LangGraph.Store.Base
  ( MatchCondition (..)
  , MatchType (..)
  , Namespace (..)
  , StoreError (..)
  , TTLConfig (..)
  )
import LangGraph.Store.Filter (Filter (..), FilterOperator (..), FilterValue (..))

-- | The migrations that create the @store@ table and its indexes.
--
-- The position of a statement in the list is its version, recorded in the
-- @store_migrations@ table once the statement has been applied. The table
-- starts with the key columns and the creation and update times; the later
-- migrations add the expiry columns and the indexes.
storeMigrations :: [Text]
storeMigrations =
  [ Text.unlines
      [ "CREATE TABLE IF NOT EXISTS store ("
      , "  prefix TEXT NOT NULL,"
      , "  key TEXT NOT NULL,"
      , "  value TEXT NOT NULL,"
      , "  created_at TEXT DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) NOT NULL,"
      , "  updated_at TEXT DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) NOT NULL,"
      , "  PRIMARY KEY (prefix, key)"
      , ")"
      ]
  , "CREATE INDEX IF NOT EXISTS idx_store_prefix ON store (prefix)"
  , "ALTER TABLE store ADD COLUMN expires_at TEXT"
  , "ALTER TABLE store ADD COLUMN ttl_minutes REAL"
  , "CREATE INDEX IF NOT EXISTS idx_store_expires_at ON store (expires_at) WHERE expires_at IS NOT NULL"
  ]

-- | The migrations that create the @store_vectors@ table.
--
-- The position of a statement in the list is its version, recorded in the
-- @vector_migrations@ table once the statement has been applied. The table
-- keeps one vector per indexed field of an item and deletes its rows when the
-- item leaves the @store@ table.
vectorMigrations :: [Text]
vectorMigrations =
  [ Text.unlines
      [ "CREATE TABLE IF NOT EXISTS store_vectors ("
      , "  prefix TEXT NOT NULL,"
      , "  key TEXT NOT NULL,"
      , "  field_name TEXT NOT NULL,"
      , "  embedding BLOB NOT NULL,"
      , "  created_at TEXT DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) NOT NULL,"
      , "  updated_at TEXT DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) NOT NULL,"
      , "  PRIMARY KEY (prefix, key, field_name),"
      , "  FOREIGN KEY (prefix, key) REFERENCES store (prefix, key) ON DELETE CASCADE"
      , ")"
      ]
  ]

-- | Serialise a namespace as the dot-joined text the @store.prefix@ column
-- holds.
namespaceToText :: Namespace -> Text
namespaceToText (Namespace labels) = Text.intercalate "." labels

-- | Read the dot-joined text of a @store.prefix@ column back into a namespace.
--
-- The empty text is the empty namespace; a stored prefix otherwise splits on
-- its period separators.
namespaceFromText :: Text -> Namespace
namespaceFromText text
  | Text.null text = Namespace []
  | otherwise = Namespace (Text.splitOn "." text)

-- | Format a time as the ISO-8601 UTC text the store writes to its @created_at@
-- and @updated_at@ columns.
formatTimestamp :: UTCTime -> Text
formatTimestamp = Text.pack . iso8601Show

-- | Parse the ISO-8601 UTC text of a @created_at@ or @updated_at@ column.
parseTimestamp :: Text -> Either StoreError UTCTime
parseTimestamp text =
  case iso8601ParseM (Text.unpack text) :: Maybe UTCTime of
    Just time -> Right time
    Nothing ->
      Left (StoreBackendError ("invalid ISO-8601 timestamp: " <> text))

-- | The time to live in minutes a put writes to @ttl_minutes@.
--
-- The three states of the put argument follow the Python @ttl@ argument:
-- 'Nothing' asks for the store default, @Just Nothing@ stores no expiry, and
-- @Just (Just minutes)@ stores that many minutes. A store without a default
-- keeps no expiry when the put does not name one.
resolvePutTTL :: Maybe TTLConfig -> Maybe (Maybe Double) -> Maybe Double
resolvePutTTL config requested =
  case requested of
    Just explicit -> explicit
    Nothing -> config >>= defaultTTL

-- | The expiry a put writes to @expires_at@ for a time to live in minutes, or
-- 'Nothing' when the item has no time to live.
expiryFromTTL :: UTCTime -> Maybe Double -> Maybe UTCTime
expiryFromTTL now = fmap (\minutes -> addUTCTime (realToFrac (minutes * 60)) now)

-- | Escape the GLOB metacharacters of a literal text.
--
-- GLOB has no @ESCAPE@ clause, so a metacharacter is wrapped in a character
-- class instead: @[@ becomes @[[]@, @*@ becomes @[*]@ and @?@ becomes @[?]@. A
-- @]@ is literal outside a class and needs no escaping.
escapeGlobLiteral :: Text -> Text
escapeGlobLiteral = Text.concatMap escapeGlobCharacter

-- | Escape one character for a GLOB literal.
escapeGlobCharacter :: Char -> Text
escapeGlobCharacter character = case character of
  '[' -> "[[]"
  '*' -> "[*]"
  '?' -> "[?]"
  _ -> Text.singleton character

-- | The SQL condition and parameters that scope a query to a namespace and its
-- descendants.
--
-- A non-empty prefix matches the namespace exactly or as a GLOB prefix followed
-- by the @.@ separator, so @foo@ matches @foo@ and @foo.child@ but not
-- @foobar@. The GLOB metacharacters of the literal are escaped, so a label such
-- as @user_1@ stays literal. An empty prefix is unconstrained and matches every
-- namespace.
namespacePrefixCondition :: [Text] -> (Text, [SQLData])
namespacePrefixCondition [] = ("TRUE", [])
namespacePrefixCondition path =
  ( "(prefix = ? OR prefix GLOB ?)"
  , [SQLText text, SQLText (escapeGlobLiteral text <> ".*")]
  )
  where
    text = Text.intercalate "." path

-- | The regular expression that matches a listing prefix or suffix on whole
-- namespace labels.
--
-- Neither LIKE nor GLOB can express one label without the period separator, so
-- a listing with a wildcard or a suffix matches this expression. @*@ matches
-- exactly one label; every other label is matched literally. A prefix stays
-- open-ended but must end on a separator, while a suffix is anchored at the end
-- and begins on one.
namespaceMatchPattern :: [Text] -> MatchType -> Text
namespaceMatchPattern path matchType = case matchType of
  MatchSuffix -> "(^|\\.)" <> body <> "\\Z"
  MatchPrefix -> "^" <> body <> "(\\.|\\Z)"
  where
    body = Text.intercalate "\\." (map segment path)
    segment part
      | part == "*" = "[^.]+"
      | otherwise = escapeRegexLiteral part

-- | Whether a namespace satisfies a listing condition, comparing whole labels.
--
-- A prefix compares from the start of the namespace and a suffix from its end.
-- A pattern label @*@ matches exactly one label and every other label is
-- compared literally, so the suffix @alice@ does not match @malice@. A
-- namespace shorter than the pattern cannot satisfy it.
namespaceMatchesCondition :: MatchCondition -> Namespace -> Bool
namespaceMatchesCondition condition (Namespace labels) =
  case matchType condition of
    MatchPrefix -> matchesPath (matchPath condition) labels
    MatchSuffix ->
      matchesPath
        (matchPath condition)
        (drop (length labels - length (matchPath condition)) labels)

-- | Whether the labels of a namespace match a pattern label by label.
matchesPath :: [Text] -> [Text] -> Bool
matchesPath pattern labels =
  length labels >= length pattern
    && and (zipWith matchesLabel pattern labels)
  where
    matchesLabel patternLabel label =
      patternLabel == "*" || patternLabel == label

-- | Escape the regular-expression metacharacters of one literal label, as the
-- Python @re.escape@ does.
escapeRegexLiteral :: Text -> Text
escapeRegexLiteral = Text.concatMap escapeRegexCharacter

-- | Escape one character for a regular expression.
escapeRegexCharacter :: Char -> Text
escapeRegexCharacter character
  | character `elem` specialCharacters = "\\" <> Text.singleton character
  | otherwise = Text.singleton character
  where
    specialCharacters = "()[]{}?*+-|^$\\.&~# \t\n\r\v\f" :: String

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

-- | Translate a parsed filter into the SQL condition that prefilters a search
-- and the parameters it binds.
--
-- A scalar exact comparison and every operator map become one conjunct per
-- filter entry and are joined with @AND@. An exact object or array is left to
-- the caller, because the text form SQLite gives a JSON object does not promise
-- the object's key order; the caller re-checks the whole filter against the
-- decoded value. A filter that contributes no conjunct is @TRUE@.
filterToCondition :: Filter -> Either StoreError (Text, [SQLData])
filterToCondition (Filter entries) = do
  compiled <- traverse entry entries
  pure (combine [condition | Just condition <- compiled])
  where
    entry (key, FilterExact value) = exactCondition key value
    entry (key, FilterOperators operators) = do
      conditions <- traverse (operatorCondition key) operators
      pure (Just (combine [condition | Just condition <- conditions]))

-- | The SQL condition of an exact filter value, or 'Nothing' when the value is
-- an object or an array that the caller must compare itself. The key is always
-- checked, even when no fragment is emitted.
exactCondition :: Text -> Value -> Either StoreError (Maybe (Text, [SQLData]))
exactCondition key value = do
  checkFilterKey key
  case value of
    Object _ -> pure Nothing
    Array _ -> pure Nothing
    _ -> Just <$> filterToSql key OpEq value

-- | The SQL condition of one operator, or 'Nothing' when the caller must
-- compare the operand itself.
--
-- An equality on an object or an array is left to the caller, and so is @$ne@,
-- because SQLite tests a missing field as null and @json_extract(...) != ?@
-- would drop an item that the filter treats as differing from a non-null
-- operand. The key is checked even when no fragment is emitted.
operatorCondition :: Text -> (FilterOperator, Value) -> Either StoreError (Maybe (Text, [SQLData]))
operatorCondition key (operator, value) = do
  checkFilterKey key
  if skipSql
    then pure Nothing
    else Just <$> filterToSql key operator value
  where
    skipSql =
      operator == OpNe
        || (operator == OpEq && isContainer value)
    isContainer (Object _) = True
    isContainer (Array _) = True
    isContainer _ = False

-- | Check a filter key before it is interpolated into a @json_extract@ path.
checkFilterKey :: Text -> Either StoreError ()
checkFilterKey key
  | validFilterKey key = Right ()
  | otherwise = Left (StoreFilterError ("invalid filter key: " <> key))

-- | Join the compiled conditions with @AND@; no condition is @TRUE@.
combine :: [(Text, [SQLData])] -> (Text, [SQLData])
combine [] = ("TRUE", [])
combine conditions =
  ( Text.intercalate " AND " (map fst conditions)
  , concatMap snd conditions
  )

-- | Encode a JSON value as the compact text a SQLite @json_extract@ comparison
-- binds.
jsonText :: Value -> Text
jsonText = Text.decodeUtf8 . LazyBytes.toStrict . encode
