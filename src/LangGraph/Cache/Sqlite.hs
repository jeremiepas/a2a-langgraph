-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The SQLite task cache, kept in a caller-supplied file.
--
-- One connection is opened when the cache is created and every operation
-- holds the 'MVar' around it, so reads and writes from several threads do not
-- interleave. The connection enables WAL mode and creates the @cache@ table
-- when it opens a new file. A stored value is serialized when it is written
-- and decoded when it is read; a read that finds an expired row deletes it,
-- and an entry written with no time to live has a null expiry and remains
-- indefinitely. Reading an empty list of keys returns an empty map. A payload
-- that does not decode fails the read with a 'CacheDecodeError' carrying the
-- full key and the serializer error, and a SQLite failure is a
-- 'CacheBackendError'; no exception escapes the cache operations.
module LangGraph.Cache.Sqlite
  ( -- * SQLite cache
    SqliteCache (..)
  , openSqliteCache
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (catch)
import Control.Monad (forM_)
import Data.Aeson (encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import Database.SQLite.Simple (Connection, Only (..), Query, SQLError)
import qualified Database.SQLite.Simple as Sqlite
import LangGraph.Cache.Base
  ( Cache (..)
  , CacheError (..)
  , FullKey
  , Namespace (..)
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeType
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , loadsTyped
  )

-- | An open SQLite cache: its get, set and clear operations and the action
-- that closes the shared connection.
data SqliteCache v = SqliteCache
  { -- | The cache operations of this file.
    sqliteCache :: Cache v
  , -- | Close the underlying connection. Further operations on the cache fail
    -- with a 'CacheBackendError' instead of using a closed connection.
    sqliteClose :: IO ()
  }

-- | Open a cache in the file at the given path.
--
-- The connection is opened once and guarded by an 'MVar'; WAL mode is enabled
-- and the @cache(ns, key, expiry, encoding, val)@ table is created when it
-- does not exist, so opening an existing cache file again does not fail. Each
-- write is encoded with 'dumpsTyped' and each read is decoded with
-- 'loadsTyped'. A time to live of @n@ seconds expires the entry @n@ seconds
-- after the write; no time to live keeps the entry forever.
openSqliteCache
  :: forall v. SerdeType v
  => FilePath
  -> SerdeConfig
  -> IO (SqliteCache v)
openSqliteCache path serde = do
  connection <- Sqlite.open path
  Sqlite.execute_ connection "PRAGMA journal_mode=WAL;"
  Sqlite.execute_ connection createCacheTable
  guarded <- newMVar (Just connection)
  pure
    SqliteCache
      { sqliteCache =
          Cache
            { cacheGet = \keys ->
                withOpenConnection guarded (\conn -> getEntries serde conn keys)
            , cacheSet = \entries ->
                withOpenConnection guarded (\conn -> setEntries conn entries)
            , cacheClear = \namespaces ->
                withOpenConnection guarded (\conn -> clearEntries conn namespaces)
            }
      , sqliteClose = modifyMVar_ guarded closeConnection
      }

-- | The @cache@ table of the Python SQLite cache.
--
-- The namespace is a JSON array in @ns@, the type tag is @encoding@ and the
-- payload is @val@. @expiry@ is Unix seconds and is null when the entry never
-- expires.
createCacheTable :: Query
createCacheTable =
  "CREATE TABLE IF NOT EXISTS cache (\n\
  \  ns TEXT NOT NULL,\n\
  \  key TEXT NOT NULL,\n\
  \  expiry REAL,\n\
  \  encoding TEXT NOT NULL,\n\
  \  val BLOB NOT NULL,\n\
  \  PRIMARY KEY (ns, key)\n\
  \);"

-- | Run an operation while holding the connection's 'MVar'.
--
-- A closed cache reports a 'CacheBackendError' rather than using a closed
-- connection, and a SQLite exception is reported as the same error.
withOpenConnection
  :: MVar (Maybe Connection)
  -> (Connection -> IO (Either CacheError a))
  -> IO (Either CacheError a)
withOpenConnection guarded action =
  withMVar guarded $ \maybeConnection ->
    case maybeConnection of
      Nothing -> pure (Left (CacheBackendError "SQLite cache is closed"))
      Just connection ->
        catch
          (action connection)
          (pure . Left . backendFailure)

-- | Close the guarded connection, keeping the close action idempotent.
closeConnection :: Maybe Connection -> IO (Maybe Connection)
closeConnection Nothing = pure Nothing
closeConnection (Just connection) = do
  Sqlite.close connection
  pure Nothing

-- | Turn a SQLite exception into a cache error.
backendFailure :: SQLError -> CacheError
backendFailure = CacheBackendError . Text.pack . show

-- | Encode a namespace as a JSON array of its segments.
--
-- A JSON array keeps a segment that contains a comma distinct from two
-- segments, unlike the comma-joined string of the Python cache.
encodeNamespace :: Namespace -> Text
encodeNamespace (Namespace segments) =
  decodeUtf8 (ByteStringLazy.toStrict (encode segments))

-- | Read the live entries among the requested keys.
--
-- The read removes every requested row whose expiry has passed and reports a
-- stored value that does not decode, or a stored type the serializer refuses,
-- as a 'CacheDecodeError' naming the full key and the serializer error.
getEntries
  :: forall v. SerdeType v
  => SerdeConfig
  -> Connection
  -> [FullKey]
  -> IO (Either CacheError (Map FullKey v))
getEntries serde connection keys = do
  now <- getPOSIXTime
  go now Map.empty keys
  where
    go _ entries [] = pure (Right entries)
    go now entries (fullKey : remaining) = do
      result <- lookupEntry serde connection now fullKey
      case result of
        Left failure -> pure (Left failure)
        Right Nothing -> go now entries remaining
        Right (Just value) ->
          go now (Map.insert fullKey value entries) remaining

-- | Read one key, deleting its row when the entry has expired.
lookupEntry
  :: forall v. SerdeType v
  => SerdeConfig
  -> Connection
  -> POSIXTime
  -> FullKey
  -> IO (Either CacheError (Maybe v))
lookupEntry serde connection now fullKey@(namespace, name) = do
  rows <-
    Sqlite.query
      connection
      "SELECT expiry, encoding, val FROM cache WHERE ns = ? AND key = ?"
      (encodeNamespace namespace, name) ::
      IO [(Maybe Double, Text, ByteString)]
  case rows of
    [] -> pure (Right Nothing)
    (expiry, encoding, payload) : _ ->
      case expiry of
        Just deadline
          | now >= realToFrac deadline -> do
              Sqlite.execute
                connection
                "DELETE FROM cache WHERE ns = ? AND key = ?"
                (encodeNamespace namespace, name)
              pure (Right Nothing)
        _ ->
          pure $
            case loadsTyped serde (TypedValue (TypeTag encoding) payload) of
              Left serdeError -> Left (CacheDecodeError fullKey serdeError)
              Right value -> Right (Just value)

-- | Serialize and store each entry.
--
-- The namespace is written as a JSON array in @ns@, the type tag as
-- @encoding@ and the payload as @val@. The expiry is Unix seconds in @expiry@,
-- or null when the entry never expires.
setEntries
  :: forall v. SerdeType v
  => Connection
  -> Map FullKey (v, Maybe Int)
  -> IO (Either CacheError ())
setEntries connection entries = do
  now <- getPOSIXTime
  Sqlite.withTransaction connection $
    forM_ (Map.toList entries) $ \(fullKey, (value, timeToLive)) -> do
      let typed = dumpsTyped value
          expiry :: Maybe Double
          expiry = fmap (\seconds -> realToFrac now + fromIntegral seconds) timeToLive
      Sqlite.execute
        connection
        "INSERT OR REPLACE INTO cache (ns, key, expiry, encoding, val) VALUES (?, ?, ?, ?, ?)"
        ( encodeNamespace (fst fullKey)
        , snd fullKey
        , expiry
        , unTypeTag (typedTag typed)
        , typedPayload typed
        )
  pure (Right ())

-- | Clear every entry, or only the named namespaces.
clearEntries
  :: Connection
  -> Maybe [Namespace]
  -> IO (Either CacheError ())
clearEntries connection namespaces = do
  case namespaces of
    Nothing -> Sqlite.execute_ connection "DELETE FROM cache"
    Just only ->
      forM_ only $ \namespace ->
        Sqlite.execute
          connection
          "DELETE FROM cache WHERE ns = ?"
          (Only (encodeNamespace namespace))
  pure (Right ())
