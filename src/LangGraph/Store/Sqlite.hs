-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The SQLite store: its set-up, get, put and delete, its search and listing,
-- its time-to-live sweep and its vector search.
module LangGraph.Store.Sqlite
  ( SqliteStore (..)
  , SqliteOptions (..)
  , StoreClock (..)
  , defaultStoreClock
  , defaultSqliteOptions
  , newSqliteStore
  , withSqliteStore
  , sqliteSetup
  , sqliteSweepTTL
  , startTTLSweeper
  , stopTTLSweeper
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, waitCatch)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Exception (Exception, finally, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Aeson (Value, eitherDecodeStrict', encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import Database.SQLite.Simple
  ( Connection
  , Only (..)
  , Query (..)
  , SQLData (..)
  , SQLError
  , execute
  , execute_
  , query
  , query_
  , withConnection
  , withTransaction
  )
import LangGraph.Store.Base
  ( GetOp (..)
  , IndexConfig (..)
  , IndexSpec (..)
  , Item (..)
  , ListNamespacesOp (..)
  , Namespace (..)
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchOp (..)
  , Store (..)
  , StoreError (..)
  , TTLConfig
  , sweepIntervalMinutes
  , validateOp
  )
import LangGraph.Store.Base.Embed
  ( cosineSimilarity
  , decodeVector32
  , encodeVector32
  , ensureEmbeddings
  , extractTexts
  )
import LangGraph.Store.Filter (Filter, filterFromValue, matchesFilter)
import LangGraph.Store.Sqlite.Schema
  ( expiryFromTTL
  , filterToCondition
  , formatTimestamp
  , namespaceFromText
  , namespaceMatchesCondition
  , namespacePrefixCondition
  , namespaceToText
  , parseTimestamp
  , resolvePutTTL
  , storeMigrations
  , vectorMigrations
  )

-- | The clock the SQLite store reads when it writes a timestamp or computes an
-- expiry.
data StoreClock = StoreClock
  { -- | Read the current time.
    currentTime :: IO UTCTime
  }

-- | The clock backed by the system time.
defaultStoreClock :: StoreClock
defaultStoreClock = StoreClock {currentTime = getCurrentTime}

-- | The configuration of a SQLite store: its optional index, its optional
-- time-to-live behaviour and the clock it reads.
data SqliteOptions = SqliteOptions
  { -- | The index configuration, or 'Nothing' to keep semantic search off.
    sqliteOptionsIndex :: !(Maybe IndexConfig)
  , -- | The time-to-live configuration, or 'Nothing' to keep it off.
    sqliteOptionsTTL :: !(Maybe TTLConfig)
  , -- | The clock the store writes with.
    sqliteOptionsClock :: !StoreClock
  }

-- | A SQLite store with no index, no time-to-live behaviour and the system
-- clock.
defaultSqliteOptions :: SqliteOptions
defaultSqliteOptions =
  SqliteOptions
    { sqliteOptionsIndex = Nothing
    , sqliteOptionsTTL = Nothing
    , sqliteOptionsClock = defaultStoreClock
    }

-- | The state of a SQLite store: one connection behind an 'MVar', the index and
-- time-to-live configuration, the clock, the background sweeper slot, the flag
-- that records whether the set-up ran and the blocking store interface.
data SqliteStore = SqliteStore
  { -- | The connection, serialised so that a batch is one transaction.
    sqliteConnection :: !(MVar Connection)
  , -- | The index configuration, or 'Nothing' when semantic search is off.
    sqliteIndex :: !(Maybe IndexConfig)
  , -- | The time-to-live configuration, or 'Nothing' when it is off.
    sqliteTTL :: !(Maybe TTLConfig)
  , -- | The clock the store writes and expires with.
    sqliteClock :: !StoreClock
  , -- | The background sweeper, or 'Nothing' when none is running.
    sqliteSweeper :: !(MVar (Maybe (Async ())))
  , -- | Whether the set-up already ran on this store.
    sqliteSetupDone :: !(IORef Bool)
  , -- | The blocking store interface backed by this state.
    sqliteStore :: Store
  }

-- | Wrap a store failure so that it can abort the transaction.
newtype SqliteFailure = SqliteFailure StoreError
  deriving stock (Show)

-- | A store failure is an exception only so that a batch can roll back.
instance Exception SqliteFailure

-- | Create a SQLite store over an open connection and run its set-up.
--
-- The connection stays owned by the store; the caller keeps it open for as long
-- as the store is used. The set-up runs before the call returns, so the first
-- operation finds the tables in place.
newSqliteStore :: Connection -> SqliteOptions -> IO SqliteStore
newSqliteStore connection options = do
  connectionVar <- newMVar connection
  sweeper <- newMVar Nothing
  setupDone <- newIORef False
  let interface =
        Store
          { storeBatch = sqliteBatch store
          , storeSupportsTTL = True
          , storeTTLConfig = sqliteTTL store
          }
      store =
        SqliteStore
          { sqliteConnection = connectionVar
          , sqliteIndex = sqliteOptionsIndex options
          , sqliteTTL = sqliteOptionsTTL options
          , sqliteClock = sqliteOptionsClock options
          , sqliteSweeper = sweeper
          , sqliteSetupDone = setupDone
          , sqliteStore = interface
          }
  sqliteSetup store
  pure store

-- | Open a database file, create a store over it, run an action and close the
-- connection afterwards.
withSqliteStore :: FilePath -> SqliteOptions -> (Store -> IO a) -> IO a
withSqliteStore path options action =
  withConnection path $ \connection -> do
    store <- newSqliteStore connection options
    action (sqliteStore store) `finally` stopTTLSweeper store

-- | Create the store schema and apply the migrations that are not recorded yet.
--
-- The first call creates the @store_migrations@ table and applies the five
-- store migrations, which create the @store@ table, its two indexes and its
-- expiry columns. With an index configuration it also creates the
-- @vector_migrations@ table and applies the vector migration, which creates the
-- @store_vectors@ table with its cascade delete. A later call does nothing.
sqliteSetup :: SqliteStore -> IO ()
sqliteSetup store =
  withMVar (sqliteConnection store) $ \connection -> do
    alreadyDone <- readIORef (sqliteSetupDone store)
    unless alreadyDone $ do
      execute_ connection "PRAGMA foreign_keys = ON"
      runMigrations connection "store_migrations" storeMigrations
      case sqliteIndex store of
        Nothing -> pure ()
        Just _ -> runMigrations connection "vector_migrations" vectorMigrations
      writeIORef (sqliteSetupDone store) True

-- | Apply the migrations of a version table whose version rows are missing.
--
-- The version table is created when it does not exist. Each statement is run
-- in order together with the insert of its version, in one transaction, so a
-- failure leaves neither the statement nor its version behind.
runMigrations :: Connection -> Text -> [Text] -> IO ()
runMigrations connection versionTable migrations = do
  execute_ connection createVersionTable
  withTransaction connection $ do
    applied <- query_ connection selectVersions :: IO [Only Int]
    let appliedVersions = Set.fromList (map fromOnly applied) :: Set Int
    forM_ (zip [0 ..] migrations) $ \(version, statement) ->
      when (Set.notMember version appliedVersions) $ do
        execute_ connection (Query statement)
        execute connection insertVersion (Only version)
  where
    createVersionTable =
      Query
        ( "CREATE TABLE IF NOT EXISTS "
            <> versionTable
            <> " (version INTEGER PRIMARY KEY)"
        )
    selectVersions =
      Query ("SELECT version FROM " <> versionTable <> " ORDER BY version")
    insertVersion =
      Query ("INSERT INTO " <> versionTable <> " (version) VALUES (?)")

-- | Delete the items whose expiry is in the past and return how many rows were
-- deleted.
--
-- The clock of the store decides what is past. An item without an expiry is
-- never deleted, and a sweep over a store that holds no expired item returns
-- @0@.
sqliteSweepTTL :: SqliteStore -> IO Int
sqliteSweepTTL store = do
  now <- currentTime (sqliteClock store)
  withMVar (sqliteConnection store) $ \connection ->
    withTransaction connection $ do
      rows <-
        query_
          connection
          "SELECT prefix, key, expires_at FROM store WHERE expires_at IS NOT NULL" ::
          IO [(Text, Text, Text)]
      let expired =
            [ (prefix, key)
            | (prefix, key, expiryText) <- rows
            , isPast expiryText
            ]
          isPast expiryText =
            case parseTimestamp expiryText of
              Right expiry -> expiry < now
              Left _ -> False
      forM_ expired $ \(prefix, key) ->
        execute
          connection
          (Query "DELETE FROM store WHERE prefix = ? AND key = ?")
          (prefix, key)
      pure (length expired)

-- | Start a background sweeper that deletes expired items at an interval and
-- return it, or 'Nothing' when the store has no time-to-live configuration.
--
-- The explicit interval is in seconds. Without one, the interval comes from
-- 'sweepIntervalMinutes' of the store's time-to-live configuration, and
-- without that it defaults to five minutes. A store that already runs a
-- sweeper returns the running one instead of starting a second. Stopping the
-- returned 'Async' or calling 'stopTTLSweeper' ends the loop.
startTTLSweeper :: SqliteStore -> Maybe Int -> IO (Maybe (Async ()))
startTTLSweeper store requestedInterval =
  case sqliteTTL store of
    Nothing -> pure Nothing
    Just config -> do
      let intervalSeconds = sweeperIntervalSeconds requestedInterval config
      modifyMVar (sqliteSweeper store) $ \current ->
        case current of
          Just running -> pure (Just running, Just running)
          Nothing -> do
            running <- async (sweeperLoop store intervalSeconds)
            pure (Just running, Just running)

-- | Stop the background sweeper of a store and wait for it to finish.
--
-- A store that runs no sweeper is left unchanged, so stopping an already
-- stopped sweeper succeeds.
stopTTLSweeper :: SqliteStore -> IO ()
stopTTLSweeper store = do
  running <- modifyMVar (sqliteSweeper store) $ \current ->
    pure (Nothing, current)
  forM_ running $ \worker -> do
    cancel worker
    void (waitCatch worker)

-- | The number of seconds a background sweeper waits between two sweeps.
--
-- An explicit interval is read in seconds. The configured interval is read in
-- minutes, and the fallback is the five-minute default. Every interval is at
-- least one second, so a zero interval cannot spin the loop.
sweeperIntervalSeconds :: Maybe Int -> TTLConfig -> Int
sweeperIntervalSeconds requestedInterval config =
  case requestedInterval of
    Just seconds -> max 1 seconds
    Nothing ->
      case sweepIntervalMinutes config of
        Just minutes -> max 1 (minutes * 60)
        Nothing -> defaultSweepIntervalSeconds

-- | The interval of the background sweeper when neither the caller nor the
-- store configuration gives one: five minutes.
defaultSweepIntervalSeconds :: Int
defaultSweepIntervalSeconds = 5 * 60

-- | Wait one interval and sweep, until the enclosing 'Async' is cancelled.
sweeperLoop :: SqliteStore -> Int -> IO ()
sweeperLoop store intervalSeconds =
  forever $ do
    threadDelay (intervalSeconds * 1000000)
    void (sqliteSweepTTL store)

-- | Run a batch in one transaction behind the connection lock.
--
-- Every operation is checked with 'validateOp' before any of them executes, so
-- one invalid operation rejects the whole batch. A successful batch returns one
-- result per operation at the same position, and the operations execute in
-- order, so a get sees the writes that precede it and the last put of one key
-- wins.
sqliteBatch :: SqliteStore -> [Op] -> IO (Either StoreError [QueryResult])
sqliteBatch store ops =
  case mapM_ validateOp ops of
    Left failure -> pure (Left failure)
    Right () -> do
      outcome <-
        try
          (try (runSqliteBatch store ops) :: IO (Either SQLError [QueryResult])) ::
          IO (Either SqliteFailure (Either SQLError [QueryResult]))
      pure $ case outcome of
        Left (SqliteFailure failure) -> Left failure
        Right (Left sqlError) ->
          Left (StoreBackendError (Text.pack (show sqlError)))
        Right (Right results) -> Right results

-- | Execute every operation of a batch in one transaction.
runSqliteBatch :: SqliteStore -> [Op] -> IO [QueryResult]
runSqliteBatch store ops =
  withMVar (sqliteConnection store) $ \connection ->
    withTransaction connection (mapM (runSqliteOp store connection) ops)

-- | Execute one operation against the connection.
runSqliteOp :: SqliteStore -> Connection -> Op -> IO QueryResult
runSqliteOp store connection = \case
  OpGet op -> do
    rows <- lookupStoredItem connection (getNamespace op) (getKey op)
    case rows of
      [] -> pure (ResultItem Nothing)
      (storedValue, storedCreatedAt, storedUpdatedAt, storedTTL) : _ -> do
        value <- either throwStoreError pure (decodeValue storedValue)
        createdAt <- either throwStoreError pure (parseTimestamp storedCreatedAt)
        updatedAt <- either throwStoreError pure (parseTimestamp storedUpdatedAt)
        refreshStoredItemTTL
          store
          connection
          (getRefreshTTL op)
          (getNamespace op)
          (getKey op)
          storedTTL
        pure
          ( ResultItem
              ( Just
                  Item
                    { itemNamespace = getNamespace op
                    , itemKey = getKey op
                    , itemValue = value
                    , itemCreatedAt = createdAt
                    , itemUpdatedAt = updatedAt
                    }
              )
          )
  OpPut op ->
    case putValue op of
      Nothing -> do
        deleteStoredVectors store connection (putNamespace op) (putKey op)
        execute
          connection
          (Query "DELETE FROM store WHERE prefix = ? AND key = ?")
          (namespaceToText (putNamespace op), putKey op)
        pure (ResultItems [])
      Just value -> do
        now <- currentTime (sqliteClock store)
        itemVectors <- either throwStoreError pure =<< embedPutVectors store (putIndex op) value
        let ttlMinutes = resolvePutTTL (sqliteTTL store) (putTTL op)
            expiresAt = expiryFromTTL now ttlMinutes
        execute
          connection
          (Query upsertItemStatement)
          ( namespaceToText (putNamespace op)
          , putKey op
          , encodeValue value
          , formatTimestamp now
          , formatTimestamp now
          , fmap formatTimestamp expiresAt
          , ttlMinutes
          )
        replaceStoredVectors store connection now (putNamespace op) (putKey op) itemVectors
        pure (ResultItems [])
  OpSearch op -> do
    results <- either throwStoreError pure =<< searchStoredItems store connection op
    pure (ResultItems results)
  OpListNamespaces op -> do
    namespaces <- listStoredNamespaces connection op
    pure (ResultNamespaces namespaces)

-- | The upsert that stores a put. The conflict branch keeps the creation time
-- of the replaced item and moves the update time to the time of the write.
upsertItemStatement :: Text
upsertItemStatement =
  Text.unlines
    [ "INSERT INTO store"
    , "  (prefix, key, value, created_at, updated_at, expires_at, ttl_minutes)"
    , "VALUES (?, ?, ?, ?, ?, ?, ?)"
    , "ON CONFLICT(prefix, key) DO UPDATE SET"
    , "  value = excluded.value,"
    , "  updated_at = excluded.updated_at,"
    , "  expires_at = excluded.expires_at,"
    , "  ttl_minutes = excluded.ttl_minutes"
    ]

-- | The field paths a put indexes, or 'Nothing' when it stores no vector.
--
-- A disabled index stores nothing. With the default index the fields come from
-- the store configuration, and an explicit field list replaces them; both are
-- ignored when the store has no index configuration.
indexFieldsFor :: Maybe IndexConfig -> IndexSpec -> Maybe [Text]
indexFieldsFor _ IndexDisabled = Nothing
indexFieldsFor Nothing _ = Nothing
indexFieldsFor (Just config) IndexDefault = Just (indexFields config)
indexFieldsFor (Just _) (IndexFields fields) = Just fields

-- | Embed the texts a put selects and pair each vector with a unique field
-- name for the @store_vectors@ row.
--
-- The field names are @field_0@, @field_1@ and so on, because the primary key
-- of @store_vectors@ holds one row per indexed text and a wildcard path can
-- select several texts from one field. The function returns one row per text,
-- or an embedding error when the embedding function returns a different number
-- of vectors.
embedPutVectors ::
  SqliteStore ->
  IndexSpec ->
  Value ->
  IO (Either StoreError [(Text, [Double])])
embedPutVectors store indexSpec value =
  case (indexFieldsFor (sqliteIndex store) indexSpec, sqliteIndex store) of
    (Just fields, Just config) -> do
      embeddings <- ensureEmbeddings (indexEmbed config) (extractTexts fields value)
      pure (fmap (zip fieldNames) embeddings)
    _ -> pure (Right [])
  where
    fieldNames = ["field_" <> Text.pack (show index) | index <- [0 :: Int ..]]

-- | Delete every vector stored for one item.
--
-- The cascade delete of the @store_vectors@ foreign key already removes the
-- rows with the item; the explicit delete also clears the vectors when an item
-- is replaced, or when a database opened by a caller has foreign keys off.
deleteStoredVectors :: SqliteStore -> Connection -> Namespace -> Text -> IO ()
deleteStoredVectors store connection namespace key =
  when (isJust (sqliteIndex store)) $
    execute
      connection
      (Query "DELETE FROM store_vectors WHERE prefix = ? AND key = ?")
      (namespaceToText namespace, key)

-- | Replace the vectors stored for one item with the vectors of its new value.
--
-- An item put with the index disabled has an empty row list, so its previous
-- vectors are removed and no new row is written.
replaceStoredVectors ::
  SqliteStore ->
  Connection ->
  UTCTime ->
  Namespace ->
  Text ->
  [(Text, [Double])] ->
  IO ()
replaceStoredVectors store connection now namespace key itemVectors = do
  deleteStoredVectors store connection namespace key
  when (isJust (sqliteIndex store)) $
    forM_ itemVectors $ \(fieldName, vector) ->
      execute
        connection
        ( Query
            "INSERT INTO store_vectors (prefix, key, field_name, embedding, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?)"
        )
        ( namespaceToText namespace
        , key
        , fieldName
        , SQLBlob (encodeVector32 vector)
        , formatTimestamp now
        , formatTimestamp now
        )

-- | Read the stored row of an item as its JSON text and its two timestamps.
lookupStoredItem ::
  Connection ->
  Namespace ->
  Text ->
  IO [(Text, Text, Text, Maybe Double)]
lookupStoredItem connection namespace key =
  query
    connection
    ( Query
        "SELECT value, created_at, updated_at, ttl_minutes FROM store WHERE prefix = ? AND key = ?"
    )
    (namespaceToText namespace, key)

-- | Move the expiry of one item to the current time plus its time to live.
--
-- The refresh happens only when the operation asks for it and the item has a
-- time to live. An item without one keeps its null expiry.
refreshStoredItemTTL ::
  SqliteStore ->
  Connection ->
  Bool ->
  Namespace ->
  Text ->
  Maybe Double ->
  IO ()
refreshStoredItemTTL store connection refresh namespace key maybeTTL =
  when refresh $
    forM_ maybeTTL $ \minutes -> do
      now <- currentTime (sqliteClock store)
      execute
        connection
        ( Query
            "UPDATE store SET expires_at = ? WHERE prefix = ? AND key = ?"
        )
        ( fmap formatTimestamp (expiryFromTTL now (Just minutes))
        , namespaceToText namespace
        , key
        )

-- | Search the stored items whose namespace starts with the operation's
-- prefix.
--
-- The prefix condition compares whole labels and the filter contributes the SQL
-- fragment that narrows the scan. The decoded items are filtered again with the
-- parsed filter, so an exact object or array is compared structurally, then
-- sorted by namespace and key. A plain search keeps every item and sets no
-- score. A search with a query and an index embeds the query, scores every item
-- that has a stored vector by its best cosine similarity, keeps only the scored
-- items and sorts them by descending score; an item without a vector does not
-- appear. The page then applies the offset and the limit. A search that
-- refreshes moves the expiry of every returned item that has a time to live to
-- the current time plus that time to live.
searchStoredItems :: SqliteStore -> Connection -> SearchOp -> IO (Either StoreError [SearchItem])
searchStoredItems store connection op =
  case compileSearch op of
    Left failure -> pure (Left failure)
    Right (statement, parameters, maybeFilter) -> do
      rows <-
        query connection (Query statement) parameters ::
          IO [(Text, Text, Text, Text, Text, Maybe Double)]
      case traverse decodeStoredRow rows of
        Left failure -> pure (Left failure)
        Right storedItems -> do
          let matching = filter (matchesStoredFilter maybeFilter . fst) storedItems
              ordered = sortOn (\(item, _) -> (itemNamespace item, itemKey item)) matching
          queryVector <- queryVectorFor store op
          case queryVector of
            Left failure -> pure (Left failure)
            Right Nothing -> do
              let page = paginate (searchLimit op) (searchOffset op) ordered
              refreshStoredItems store connection op page
              pure (Right (map (searchItemFromItem . fst) page))
            Right (Just vector) -> do
              storedVectors <- readStoredVectors connection op
              let page =
                    paginate
                      (searchLimit op)
                      (searchOffset op)
                      (rankStoredItems vector storedVectors ordered)
              refreshStoredItems store connection op (map fst page)
              pure
                ( Right
                    [ (searchItemFromItem item) {searchItemScore = Just score}
                    | ((item, _), score) <- page
                    ]
                )

-- | Embed the query of a search when the store has an index and the query is
-- not empty. A store without an index, or a search without a query, returns
-- 'Nothing' and behaves like a plain search.
queryVectorFor :: SqliteStore -> SearchOp -> IO (Either StoreError (Maybe [Double]))
queryVectorFor store op =
  case searchQuery op of
    Just requestedQuery
      | not (Text.null requestedQuery) ->
          case sqliteIndex store of
            Nothing -> pure (Right Nothing)
            Just config -> do
              embedded <- ensureEmbeddings (indexEmbed config) [requestedQuery]
              pure $ case embedded of
                Left failure -> Left failure
                Right (vector : _) -> Right (Just vector)
                Right [] -> Right Nothing
    _ -> pure (Right Nothing)

-- | Read the vectors of every item under the search prefix, grouped by the
-- namespace and key of their item.
--
-- The table holds one row per indexed text, so an item can carry several
-- vectors and its best similarity is the largest of their scores.
readStoredVectors ::
  Connection ->
  SearchOp ->
  IO (Map (Namespace, Text) [[Double]])
readStoredVectors connection op = do
  let (condition, parameters) =
        namespacePrefixCondition (unNamespace (searchNamespace op))
  rows <-
    query
      connection
      (Query ("SELECT prefix, key, embedding FROM store_vectors WHERE " <> condition))
      parameters ::
      IO [(Text, Text, ByteString)]
  pure
    ( Map.fromListWith
        (++)
        [ ((namespaceFromText prefix, key), [decodeVector32 blob])
        | (prefix, key, blob) <- rows
        ]
    )

-- | Assign every item its best cosine score and sort the scored items by
-- descending score.
--
-- An item without a stored vector is dropped, because only items with at least
-- one vector appear in a search with a query. Ties keep the namespace-then-key
-- order of the candidates, so pagination is stable.
rankStoredItems ::
  [Double] ->
  Map (Namespace, Text) [[Double]] ->
  [(Item, Maybe Double)] ->
  [((Item, Maybe Double), Double)]
rankStoredItems queryEmbedding vectors items =
  sortOn
    (\((item, _), score) -> (negate score, itemNamespace item, itemKey item))
    [ (itemWithTTL, best)
    | itemWithTTL@(item, _) <- items
    , Just best <- [bestScore item]
    ]
  where
    bestScore item =
      case Map.lookup (itemNamespace item, itemKey item) vectors of
        Just vectorsForItem ->
          case map (cosineSimilarity queryEmbedding) vectorsForItem of
            [] -> Nothing
            scores -> Just (maximum scores)
        Nothing -> Nothing

-- | Keep at most a limit of items after skipping an offset.
paginate :: Int -> Int -> [a] -> [a]
paginate limit offset =
  take (max 0 limit) . drop (max 0 offset)

-- | Refresh the expiry of the returned items that have a time to live.
refreshStoredItems ::
  SqliteStore ->
  Connection ->
  SearchOp ->
  [(Item, Maybe Double)] ->
  IO ()
refreshStoredItems store connection op =
  mapM_ $ \(item, storedTTL) ->
    refreshStoredItemTTL
      store
      connection
      (searchRefreshTTL op)
      (itemNamespace item)
      (itemKey item)
      storedTTL

-- | Compile a plain search into its SQL statement, its parameters and the
-- filter the decoded items are checked against.
compileSearch :: SearchOp -> Either StoreError (Text, [SQLData], Maybe Filter)
compileSearch op = do
  let (prefixCondition, prefixParameters) =
        namespacePrefixCondition (unNamespace (searchNamespace op))
  (filterCondition, filterParameters, parsedFilter) <-
    case searchFilter op of
      Nothing -> pure ("TRUE", [], Nothing)
      Just value -> do
        parsed <- filterFromValue value
        (condition, parameters) <- filterToCondition parsed
        pure (condition, parameters, Just parsed)
  let statement =
        "SELECT prefix, key, value, created_at, updated_at, ttl_minutes FROM store WHERE "
          <> prefixCondition
          <> " AND "
          <> filterCondition
  pure
    ( statement
    , prefixParameters <> filterParameters
    , parsedFilter
    )

-- | Decode one stored row into an item and its time to live in minutes, with
-- its namespace read back from the dot-joined prefix.
decodeStoredRow ::
  (Text, Text, Text, Text, Text, Maybe Double) ->
  Either StoreError (Item, Maybe Double)
decodeStoredRow (prefix, key, storedValue, storedCreatedAt, storedUpdatedAt, storedTTL) = do
  value <- decodeValue storedValue
  createdAt <- parseTimestamp storedCreatedAt
  updatedAt <- parseTimestamp storedUpdatedAt
  pure
    ( Item
        { itemNamespace = namespaceFromText prefix
        , itemKey = key
        , itemValue = value
        , itemCreatedAt = createdAt
        , itemUpdatedAt = updatedAt
        }
    , storedTTL
    )

-- | Whether a decoded item satisfies the parsed filter, or every item when the
-- search has no filter.
matchesStoredFilter :: Maybe Filter -> Item -> Bool
matchesStoredFilter maybeFilter item =
  maybe True (\filterValue -> matchesFilter filterValue (itemValue item)) maybeFilter

-- | Turn a stored item into a scoreless search result.
searchItemFromItem :: Item -> SearchItem
searchItemFromItem item =
  SearchItem
    { searchItemNamespace = itemNamespace item
    , searchItemKey = itemKey item
    , searchItemValue = itemValue item
    , searchItemCreatedAt = itemCreatedAt item
    , searchItemUpdatedAt = itemUpdatedAt item
    , searchItemScore = Nothing
    }

-- | List the namespaces that hold at least one item.
--
-- Every prefix in the store becomes a namespace and must satisfy every listing
-- condition, comparing whole labels with @*@ matching exactly one label. A
-- maximum depth truncates every result and removes the duplicates; the
-- namespaces are sorted, the first offset is skipped and at most the limit is
-- returned.
listStoredNamespaces :: Connection -> ListNamespacesOp -> IO [Namespace]
listStoredNamespaces connection op = do
  prefixes <-
    query_ connection "SELECT DISTINCT prefix FROM store" :: IO [Only Text]
  let candidates = map (namespaceFromText . fromOnly) prefixes
      matching = filter satisfies candidates
      truncated = map (truncateNamespace (listMaxDepth op)) matching
      ordered = Set.toAscList (Set.fromList truncated)
  pure
    ( take (max 0 (listLimit op))
        . drop (max 0 (listOffset op))
        $ ordered
    )
  where
    satisfies namespace =
      all (`namespaceMatchesCondition` namespace) (listConditions op)

-- | Keep at most the given number of leading labels of a namespace.
truncateNamespace :: Maybe Int -> Namespace -> Namespace
truncateNamespace depth (Namespace labels) =
  case depth of
    Nothing -> Namespace labels
    Just count -> Namespace (take (max 0 count) labels)

-- | Encode a JSON value as the compact text the @store.value@ column holds.
encodeValue :: Value -> Text
encodeValue = Text.decodeUtf8 . LazyBytes.toStrict . encode

-- | Decode the JSON text of a @store.value@ column.
decodeValue :: Text -> Either StoreError Value
decodeValue text =
  case eitherDecodeStrict' (Text.encodeUtf8 text) of
    Left message ->
      Left
        ( StoreBackendError
            ("invalid stored JSON value: " <> Text.pack message)
        )
    Right value -> Right value

-- | Abort the transaction with a store failure.
throwStoreError :: StoreError -> IO a
throwStoreError = throwIO . SqliteFailure
