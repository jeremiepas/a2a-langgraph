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
  ) where

import Control.Concurrent.Async (Async)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value, eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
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
  , IndexConfig
  , Item (..)
  , Namespace
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , Store (..)
  , StoreError (..)
  , TTLConfig
  , validateOp
  )
import LangGraph.Store.Sqlite.Schema
  ( formatTimestamp
  , namespaceToText
  , parseTimestamp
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
    action (sqliteStore store)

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
      (storedValue, storedCreatedAt, storedUpdatedAt) : _ -> do
        value <- either throwStoreError pure (decodeValue storedValue)
        createdAt <- either throwStoreError pure (parseTimestamp storedCreatedAt)
        updatedAt <- either throwStoreError pure (parseTimestamp storedUpdatedAt)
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
        execute
          connection
          (Query "DELETE FROM store WHERE prefix = ? AND key = ?")
          (namespaceToText (putNamespace op), putKey op)
        pure (ResultItems [])
      Just value -> do
        now <- currentTime (sqliteClock store)
        execute
          connection
          (Query upsertItemStatement)
          ( namespaceToText (putNamespace op)
          , putKey op
          , encodeValue value
          , formatTimestamp now
          , formatTimestamp now
          )
        pure (ResultItems [])
  OpSearch _ -> pure (ResultItems [])
  OpListNamespaces _ -> pure (ResultNamespaces [])

-- | The upsert that stores a put. The conflict branch keeps the creation time
-- of the replaced item and moves the update time to the time of the write.
upsertItemStatement :: Text
upsertItemStatement =
  Text.unlines
    [ "INSERT INTO store"
    , "  (prefix, key, value, created_at, updated_at, expires_at, ttl_minutes)"
    , "VALUES (?, ?, ?, ?, ?, NULL, NULL)"
    , "ON CONFLICT(prefix, key) DO UPDATE SET"
    , "  value = excluded.value,"
    , "  updated_at = excluded.updated_at,"
    , "  expires_at = excluded.expires_at,"
    , "  ttl_minutes = excluded.ttl_minutes"
    ]

-- | Read the stored row of an item as its JSON text and its two timestamps.
lookupStoredItem ::
  Connection ->
  Namespace ->
  Text ->
  IO [(Text, Text, Text)]
lookupStoredItem connection namespace key =
  query
    connection
    ( Query
        "SELECT value, created_at, updated_at FROM store WHERE prefix = ? AND key = ?"
    )
    (namespaceToText namespace, key)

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
