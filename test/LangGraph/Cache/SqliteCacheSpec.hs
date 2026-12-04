module LangGraph.Cache.SqliteCacheSpec (spec) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Database.SQLite.Simple as Sqlite
import LangGraph.Cache.Base (Cache (..), Namespace (..))
import LangGraph.Cache.Sqlite (SqliteCache (..), openSqliteCache)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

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
