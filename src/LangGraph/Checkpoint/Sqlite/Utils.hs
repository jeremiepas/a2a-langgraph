-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Shared helpers for the SQLite checkpoint saver.
module LangGraph.Checkpoint.Sqlite.Utils
  ( searchWhere
  , metadataPredicate
  , validFilterKey
  , pendingWritesSql
  , writeRowSortKey
  , loadPendingWrites
  ) where

import Data.Aeson (Value, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Int (Int64)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Database.SQLite.Simple (Query (..), SQLData (..))
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointNamespace (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , SaverError (..)
  , ThreadId (..)
  , writesSortKey
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (..)
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , loadsTyped
  )

-- | The select that lists the checkpoint rows a base configuration, a metadata
-- filter, a @before@ cursor and a limit address, newest first by descending
-- checkpoint identifier.
--
-- A base configuration always filters by thread; its namespace and checkpoint
-- identifier filter the result only when they are present. With no base
-- configuration the select has no configuration predicate, so every thread and
-- namespace is listed. Each metadata filter key adds a predicate on the stored
-- JSON metadata; an invalid key returns an invalid-filter-key error before any
-- statement is built. A @before@ configuration whose checkpoint identifier is
-- present adds @checkpoint_id < ?@, so the named checkpoint and every greater
-- identifier are excluded. A limit adds @LIMIT ?@, with a non-positive limit
-- bound as zero so it returns no row; no limit leaves every matching row. The
-- returned parameters are the bound values of those predicates and the limit,
-- in the order they appear, so no caller interpolates a filter value into the
-- statement.
searchWhere ::
  Maybe CheckpointConfig ->
  Map Text (Maybe MetadataValue) ->
  Maybe CheckpointConfig ->
  Maybe Int ->
  Either SaverError (Query, [SQLData])
searchWhere baseConfig metadataFilter before limit = do
  (metadataConditions, metadataParameters) <- metadataPredicate metadataFilter
  let conditions = configConditions <> metadataConditions <> beforeConditions
      whereClause =
        case conditions of
          [] -> ""
          _ -> " WHERE " <> T.intercalate " AND " conditions
      limitClause =
        case limit of
          Nothing -> ""
          Just _ -> " LIMIT ?"
      limitParameters =
        case limit of
          Nothing -> []
          Just count -> [SQLInteger (fromIntegral (max 0 count))]
  pure
    ( Query (selectColumns <> whereClause <> " ORDER BY checkpoint_id DESC" <> limitClause)
    , configParameters <> metadataParameters <> beforeParameters <> limitParameters
    )
  where
    configConditions =
      case baseConfig of
        Nothing -> []
        Just base ->
          ["thread_id = ?"]
            <> ["checkpoint_ns = ?" | Just _ <- [configNamespace base]]
            <> ["checkpoint_id = ?" | Just _ <- [configCheckpoint base]]
    configParameters =
      case baseConfig of
        Nothing -> []
        Just base ->
          [SQLText (unThreadId (configThreadId base))]
            <> maybe [] (pure . SQLText . unCheckpointNamespace) (configNamespace base)
            <> maybe [] (pure . SQLText . unCheckpointId) (configCheckpoint base)
    beforeCheckpoint = before >>= configCheckpoint
    beforeConditions =
      case beforeCheckpoint of
        Just _ -> ["checkpoint_id < ?"]
        Nothing -> []
    beforeParameters =
      case beforeCheckpoint of
        Just checkpoint -> [SQLText (unCheckpointId checkpoint)]
        Nothing -> []

-- | The checkpoint columns 'searchWhere' selects, in the order the saver reads
-- a checkpoint row.
selectColumns :: Text
selectColumns =
  "SELECT thread_id, checkpoint_ns, checkpoint_id, parent_checkpoint_id, "
    <> "type, checkpoint, metadata FROM checkpoints"

-- | Build the metadata predicates of a list query, one per requested key.
--
-- Each predicate compares the value the JSON path @$.<key>@ extracts from the
-- stored metadata with a bound value. Every key is validated with
-- 'validFilterKey' before it is placed in the path, so an invalid key returns a
-- 'SaverUnsupported' error naming that key instead of an unbound SQL fragment.
-- A key that the filter maps to 'Nothing' is a missing value and is compared
-- with @IS@.
metadataPredicate ::
  Map Text (Maybe MetadataValue) ->
  Either SaverError ([Text], [SQLData])
metadataPredicate metadataFilter = do
  entries <- traverse predicateEntry (Map.toList metadataFilter)
  pure (map fst entries, map snd entries)
  where
    predicateEntry (key, value)
      | validFilterKey key =
          let (operator, parameter) = metadataPredicateValue value
           in Right
                ( "json_extract(CAST(metadata AS TEXT), '$." <> key <> "') " <> operator
                , parameter
                )
      | otherwise =
          Left (SaverUnsupported ("invalid filter key: " <> key))

-- | The operator and bound value of one metadata filter value.
--
-- A missing value uses @IS@ and binds SQL null, a boolean binds @1@ or @0@, a
-- text, integer or floating-point value binds itself for equality, and an
-- object or list binds its compact JSON text, which is the shape SQLite's
-- @json_extract@ returns for that value.
metadataPredicateValue :: Maybe MetadataValue -> (Text, SQLData)
metadataPredicateValue Nothing = ("IS ?", SQLNull)
metadataPredicateValue (Just value) =
  case value of
    MetaText text -> ("= ?", SQLText text)
    MetaInt number -> ("= ?", SQLInteger (fromIntegral number))
    MetaDouble number -> ("= ?", SQLFloat number)
    MetaBool boolean -> ("= ?", SQLInteger (if boolean then 1 else 0))
    MetaMap fields -> ("= ?", SQLText (compactMetadataJson (MetaMap fields)))
    MetaList values -> ("= ?", SQLText (compactMetadataJson (MetaList values)))

-- | Render one metadata value as compact JSON text, the form SQLite's
-- @json_extract@ returns for an object or a list.
compactMetadataJson :: MetadataValue -> Text
compactMetadataJson =
  decodeUtf8 . ByteStringLazy.toStrict . Aeson.encode . metadataValueJson

-- | Render one metadata value as its JSON value, matching the encoding the
-- checkpoint saver stores.
metadataValueJson :: MetadataValue -> Value
metadataValueJson value =
  case value of
    MetaText text -> toJSON text
    MetaInt number -> toJSON number
    MetaDouble number -> toJSON number
    MetaBool boolean -> toJSON boolean
    MetaMap fields ->
      object
        [ AesonKey.fromText key .= metadataValueJson field
        | (key, field) <- Map.toList fields
        ]
    MetaList values -> toJSON (map metadataValueJson values)

-- | Whether a metadata filter key is safe to place in a SQL JSON path.
--
-- A valid key is non-empty and contains only ASCII letters, digits,
-- underscores, dots and hyphens, which admits ordinary JSON property names and
-- dotted paths while rejecting quote and comment characters.
validFilterKey :: Text -> Bool
validFilterKey key =
  not (T.null key) && T.all allowed key
  where
    allowed character =
      (character >= 'a' && character <= 'z')
        || (character >= 'A' && character <= 'Z')
        || (character >= '0' && character <= '9')
        || character == '_'
        || character == '.'
        || character == '-'

-- | The select that reads a checkpoint's pending writes, in the column order
-- @(task_id, channel, type, value, task_path, idx)@.
--
-- When the database is a legacy one opened read-only, the @task_path@ column
-- could not be added; 'False' makes the statement select the empty string in
-- its place, so the rows still load and a pathless write still sorts before
-- every write that has a task path.
pendingWritesSql :: Bool -> Query
pendingWritesSql hasTaskPath =
  Query $
    "SELECT task_id, channel, type, value, "
      <> (if hasTaskPath then "task_path" else "''")
      <> ", idx FROM writes "
      <> "WHERE thread_id = ? AND checkpoint_ns = ? AND checkpoint_id = ?"

-- | The sort key of a stored write row: task path, then task identifier, then
-- index.
--
-- A write stored without a task path has the empty path and therefore sorts
-- before every write with one, and the task path is compared before the task
-- identifier, so two parallel writes replay in task-path order even when their
-- task identifiers sort the other way.
writeRowSortKey :: Text -> Text -> Int64 -> (Text, Text, Int)
writeRowSortKey taskPath taskId idx =
  writesSortKey taskPath taskId (fromIntegral idx)

-- | Sort pending-write rows by task path, then task identifier, then index.
--
-- A row is @(task_id, channel, type, value, task_path, idx)@, the column order
-- of 'pendingWritesSql'. This is the order a superstep replays them.
orderPendingWrites ::
  [(Text, Text, Maybe Text, Maybe ByteString, Text, Int64)] ->
  [(Text, Text, Maybe Text, Maybe ByteString, Text, Int64)]
orderPendingWrites =
  List.sortOn $ \(taskId, _channel, _tag, _value, taskPath, idx) ->
    writeRowSortKey taskPath taskId idx

-- | Decode the rows of 'pendingWritesSql' in the order a superstep replays
-- them: by task path, then task identifier, then index.
--
-- The row columns are @(task_id, channel, type, value, task_path, idx)@. Only
-- the task identifier, channel and decoded value are kept; the task path,
-- index and type tag are not returned.
loadPendingWrites ::
  SerdeType v =>
  SerdeConfig ->
  [(Text, Text, Maybe Text, Maybe ByteString, Text, Int64)] ->
  Either SaverError [PendingWrite v]
loadPendingWrites serde rows =
  traverse decodeRow (orderPendingWrites rows)
  where
    decodeRow (taskId, channel, storedType, storedValue, _taskPath, _idx) =
      case (storedType, storedValue) of
        (Just tag, Just payload) -> do
          value <-
            first SaverDecode (loadsTyped serde (TypedValue (TypeTag tag) payload))
          pure
            PendingWrite
              { pendingTaskId = taskId
              , pendingChannel = channel
              , pendingValue = value
              }
        _ ->
          Left
            ( SaverDecode
                (DecodeFailed (TypeTag "pending write") "write row has no type or value")
            )
