module LangGraph.Cache.SqliteCacheSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.Aeson (decodeStrict)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Database.SQLite.Simple as Sqlite
import LangGraph.Cache.Base (Cache (..), CacheError (..), Namespace (..))
import LangGraph.Cache.Sqlite (SqliteCache (..), openSqliteCache)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )

-- | Run the action with a path that does not exist yet, so opening the cache
-- creates the file. The file and its WAL sidecars are removed afterwards.
withTempDatabasePath :: (FilePath -> IO a) -> IO a
withTempDatabasePath = bracket create remove
  where
    create = do
      directory <- getTemporaryDirectory
      (path, handle) <- openTempFile directory "a2a-langgraph-sqlite-cache.db"
      hClose handle
      removeFile path
      pure path
    remove path =
      mapM_ removeIfPresent [path, path <> "-wal", path <> "-shm"]
    removeIfPresent path =
      void (try (removeFile path) :: IO (Either IOException ()))

-- | The tests of the SQLite task cache.
spec :: Spec
spec = describe "LangGraph.Cache.Sqlite" $ do
  it "creates the cache table when it opens a new file" $
    withTempDatabasePath $ \path -> do
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      sqliteClose cache
      connection <- Sqlite.open path
      tables <-
        Sqlite.query_
          connection
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'cache'" ::
          IO [Sqlite.Only Text]
      Sqlite.close connection
      tables `shouldBe` [Sqlite.Only ("cache" :: Text)]

  it "opens the same path a second time without failing" $
    withTempDatabasePath $ \path -> do
      first <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      sqliteClose first
      second <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      sqliteClose second

  it "enables WAL journal mode" $
    withTempDatabasePath $ \path -> do
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      sqliteClose cache
      connection <- Sqlite.open path
      modes <-
        Sqlite.query_ connection "PRAGMA journal_mode" :: IO [Sqlite.Only Text]
      Sqlite.close connection
      modes `shouldBe` [Sqlite.Only ("wal" :: Text)]

  it "stores the namespace as JSON and the tag, payload and expiry in their columns" $
    withTempDatabasePath $ \path -> do
      let namespace = Namespace ["graph,node", "child"]
          key = (namespace, "key1" :: Text)
          value = 42 :: Int
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet (sqliteCache cache) (Map.singleton key (value, Nothing))
        `shouldReturn` Right ()
      sqliteClose cache
      connection <- Sqlite.open path
      rows <-
        Sqlite.query_
          connection
          "SELECT ns, key, expiry, encoding, val FROM cache" ::
          IO [(Text, Text, Maybe Double, Text, ByteString)]
      Sqlite.close connection
      case rows of
        [(namespaceJson, storedKey, expiry, encoding, payload)] -> do
          (decodeStrict (encodeUtf8 namespaceJson) :: Maybe [Text])
            `shouldBe` Just ["graph,node", "child"]
          storedKey `shouldBe` "key1"
          expiry `shouldBe` Nothing
          encoding `shouldBe` "int"
          payload `shouldBe` typedPayload (dumpsTyped value)
        _ -> expectationFailure "expected exactly one cache row"

  it "stores a time to live as a Unix-seconds expiry" $
    withTempDatabasePath $ \path -> do
      let namespace = Namespace ["graph", "node"]
          key = (namespace, "ttl_key" :: Text)
      before <- getPOSIXTime
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet (sqliteCache cache) (Map.singleton key (7 :: Int, Just 60))
        `shouldReturn` Right ()
      sqliteClose cache
      after <- getPOSIXTime
      connection <- Sqlite.open path
      rows <-
        Sqlite.query_
          connection
          "SELECT expiry FROM cache" ::
          IO [Sqlite.Only (Maybe Double)]
      Sqlite.close connection
      case rows of
        [Sqlite.Only (Just deadline)] -> do
          deadline `shouldSatisfy` (>= realToFrac before + 59)
          deadline `shouldSatisfy` (<= realToFrac after + 61)
        _ -> expectationFailure "expected a numeric expiry"

  it "deletes an expired row when it reads it" $
    withTempDatabasePath $ \path -> do
      let namespace = Namespace ["graph", "node"]
          key = (namespace, "ttl_key" :: Text)
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet (sqliteCache cache) (Map.singleton key (7 :: Int, Just 1))
        `shouldReturn` Right ()
      threadDelay 1100000
      cacheGet (sqliteCache cache) [key] `shouldReturn` Right Map.empty
      connection <- Sqlite.open path
      rows <-
        Sqlite.query_
          connection
          "SELECT key FROM cache" ::
          IO [Sqlite.Only Text]
      Sqlite.close connection
      rows `shouldBe` []
      cacheGet (sqliteCache cache) [key] `shouldReturn` Right Map.empty
      sqliteClose cache

  it "reads back namespace segments that contain a comma" $
    withTempDatabasePath $ \path -> do
      let commaNamespace = Namespace ["graph,node", "child,segment"]
          otherNamespace = Namespace ["graph", "node,child"]
          commaKey = (commaNamespace, "comma_key" :: Text)
          otherKey = (otherNamespace, "other_key" :: Text)
          entries =
            Map.fromList
              [ (commaKey, (1 :: Int, Nothing))
              , (otherKey, (2, Nothing))
              ]
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet (sqliteCache cache) entries `shouldReturn` Right ()
      cacheGet (sqliteCache cache) [commaKey, otherKey]
        `shouldReturn` Right
          (Map.fromList [(commaKey, 1), (otherKey, 2)])
      sqliteClose cache

  it "keeps a value across a reopen" $
    withTempDatabasePath $ \path -> do
      let namespace = Namespace ["graph", "node"]
          key = (namespace, "key1" :: Text)
          value = Map.singleton ("result" :: Text) (42 :: Int)
      first <-
        openSqliteCache path defaultSerdeConfig ::
        IO (SqliteCache (Map Text Int))
      cacheSet (sqliteCache first) (Map.singleton key (value, Nothing))
        `shouldReturn` Right ()
      sqliteClose first
      second <-
        openSqliteCache path defaultSerdeConfig ::
        IO (SqliteCache (Map Text Int))
      cacheGet (sqliteCache second) [key]
        `shouldReturn` Right (Map.singleton key value)
      sqliteClose second

  it "clears one namespace and leaves the other" $
    withTempDatabasePath $ \path -> do
      let firstNamespace = Namespace ["graph1", "node"]
          secondNamespace = Namespace ["graph2", "node"]
          firstKey = (firstNamespace, "key" :: Text)
          secondKey = (secondNamespace, "key" :: Text)
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet
        (sqliteCache cache)
        ( Map.fromList
            [ (firstKey, (1, Nothing))
            , (secondKey, (2, Nothing))
            ]
        )
        `shouldReturn` Right ()
      cacheClear (sqliteCache cache) (Just [firstNamespace])
        `shouldReturn` Right ()
      cacheGet (sqliteCache cache) [firstKey, secondKey]
        `shouldReturn` Right (Map.singleton secondKey 2)
      sqliteClose cache

  it "reports a corrupted payload with the full key and the decode failure" $
    withTempDatabasePath $ \path -> do
      let namespace = Namespace ["graph", "node"]
          key = (namespace, "corrupt_key" :: Text)
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      cacheSet (sqliteCache cache) (Map.singleton key (42 :: Int, Nothing))
        `shouldReturn` Right ()
      connection <- Sqlite.open path
      Sqlite.execute
        connection
        "UPDATE cache SET val = ?"
        (Sqlite.Only ("not-cbor" :: ByteString))
      Sqlite.close connection
      result <- cacheGet (sqliteCache cache) [key]
      result
        `shouldSatisfy` \case
          Left (CacheDecodeError failedKey (DecodeFailed tag _)) ->
            failedKey == key && tag == TypeTag "int"
          _ -> False
      sqliteClose cache

  it "reports a SQLite failure as a backend error without throwing" $
    withTempDatabasePath $ \path -> do
      let key = (Namespace ["graph", "node"], "key" :: Text)
      cache <- openSqliteCache path defaultSerdeConfig :: IO (SqliteCache Int)
      connection <- Sqlite.open path
      Sqlite.execute_ connection "DROP TABLE cache"
      Sqlite.close connection
      result <- cacheGet (sqliteCache cache) [key]
      result `shouldSatisfy` \case
        Left (CacheBackendError _) -> True
        _ -> False
      sqliteClose cache
