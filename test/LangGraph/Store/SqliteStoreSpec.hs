module LangGraph.Store.SqliteStoreSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.SQLite.Simple (Connection, Only (..), query_, withConnection)
import LangGraph.Store.Base
  ( IndexConfig (..)
  , IndexSpec (..)
  , Item (..)
  , Namespace (..)
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , Store (..)
  , StoreError (..)
  , defaultGetOp
  , defaultPutOp
  , storeDelete
  , storeGet
  , storePut
  )
import LangGraph.Store.Sqlite
  ( SqliteOptions (..)
  , SqliteStore (..)
  , StoreClock (..)
  , defaultSqliteOptions
  , newSqliteStore
  , sqliteSetup
  )
import LangGraph.Store.Sqlite.Schema (formatTimestamp)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The tests of the SQLite set-up, its migration tables and its get, put and
-- delete batch.
spec :: Spec
spec = describe "LangGraph.Store.Sqlite" $ do
  describe "sqliteSetup" $ do
    it "setupTwice: runs the set-up twice on a new database without failing" $
      withConnection ":memory:" $ \connection -> do
        store <-
          newSqliteStore
            connection
            defaultSqliteOptions {sqliteOptionsIndex = Just indexConfiguration}
        sqliteSetup store
        sqliteSetup store
        storeRows <-
          query_ connection "SELECT COUNT(*) FROM store_migrations" :: IO [Only Int]
        map fromOnly storeRows `shouldBe` [5]
        vectorRows <-
          query_ connection "SELECT COUNT(*) FROM vector_migrations" :: IO [Only Int]
        map fromOnly vectorRows `shouldBe` [1]
        tables <-
          query_ connection
            "SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('store', 'store_vectors') ORDER BY name" ::
            IO [Only Text]
        map fromOnly tables `shouldBe` ["store", "store_vectors"]

    it "migrationVersions: records five store and one vector migration and creates both tables" $
      withConnection ":memory:" $ \connection -> do
        store <-
          newSqliteStore
            connection
            defaultSqliteOptions {sqliteOptionsIndex = Just indexConfiguration}
        sqliteSetup store
        storeVersions <-
          query_ connection
            "SELECT version FROM store_migrations ORDER BY version" ::
            IO [Only Int]
        map fromOnly storeVersions `shouldBe` [0 .. 4]
        vectorVersions <-
          query_ connection
            "SELECT version FROM vector_migrations ORDER BY version" ::
            IO [Only Int]
        map fromOnly vectorVersions `shouldBe` [0]
        tables <-
          query_ connection
            "SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('store', 'store_vectors') ORDER BY name" ::
            IO [Only Text]
        map fromOnly tables `shouldBe` ["store", "store_vectors"]

  describe "storeBatch" $ do
    it "writtenItemRoundTrips: returns the namespace, key, value and ISO-8601 timestamps" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection fixedClockOptions
        let interface = sqliteStore store
            namespace = Namespace ["users", "123"]
            value = object ["theme" .= ("dark" :: Text)]
        expectRight
          =<< storePut interface namespace "prefs" value IndexDefault Nothing
        written <- expectItem =<< storeGet interface namespace "prefs" Nothing
        itemNamespace written `shouldBe` namespace
        itemKey written `shouldBe` "prefs"
        itemValue written `shouldBe` value
        itemCreatedAt written `shouldBe` fixedTime
        itemUpdatedAt written `shouldBe` fixedTime
        rows <-
          query_ connection "SELECT created_at, updated_at FROM store" ::
            IO [(Text, Text)]
        rows
          `shouldBe` [(formatTimestamp fixedTime, formatTimestamp fixedTime)]

    it "getIsNamespaced: keeps a key invisible in another namespace and for a missing key" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            documents = Namespace ["test", "documents"]
            otherDocuments = Namespace ["test", "other_documents"]
        expectRight
          =<< storePut
            interface
            documents
            "doc1"
            (object ["title" .= ("First" :: Text)])
            IndexDefault
            Nothing
        otherNamespace <- expectRight =<< storeGet interface otherDocuments "doc1" Nothing
        otherNamespace `shouldBe` Nothing
        missingKey <- expectRight =<< storeGet interface documents "doc2" Nothing
        missingKey `shouldBe` Nothing

    it "putReplacesAndDeleteRemoves: replaces the value and deletes the item" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["test", "documents"]
        expectRight
          =<< storePut
            interface
            namespace
            "doc1"
            (object ["title" .= ("First" :: Text)])
            IndexDefault
            Nothing
        first <- expectItem =<< storeGet interface namespace "doc1" Nothing
        expectRight
          =<< storePut
            interface
            namespace
            "doc1"
            (object ["title" .= ("Updated" :: Text)])
            IndexDefault
            Nothing
        replaced <- expectItem =<< storeGet interface namespace "doc1" Nothing
        itemValue replaced `shouldBe` object ["title" .= ("Updated" :: Text)]
        itemCreatedAt replaced `shouldBe` itemCreatedAt first
        itemUpdatedAt replaced `shouldSatisfy` (>= itemUpdatedAt first)
        rowCount <- countRows connection
        rowCount `shouldBe` 1
        expectRight =<< storeDelete interface namespace "doc1"
        removed <- expectRight =<< storeGet interface namespace "doc1" Nothing
        removed `shouldBe` Nothing
        afterDelete <- countRows connection
        afterDelete `shouldBe` 0

    it "returns one ordered result per get, put and delete operation" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["test", "foo"]
            value = object ["data" .= ("value" :: Text)]
        expectRight
          =<< storePut interface namespace "key1" value IndexDefault Nothing
        results <-
          expectRight
            =<< storeBatch
              interface
              [ OpGet (defaultGetOp namespace "key1")
              , OpPut (defaultPutOp namespace "key2" value)
              , OpGet (defaultGetOp namespace "key2")
              , OpPut (defaultPutOp namespace "key2" value) {putValue = Nothing}
              , OpGet (defaultGetOp namespace "key2")
              ]
        case results of
          [ ResultItem (Just first)
            , ResultItems []
            , ResultItem (Just second)
            , ResultItems []
            , ResultItem Nothing
            ] -> do
              itemKey first `shouldBe` "key1"
              itemValue first `shouldBe` value
              itemKey second `shouldBe` "key2"
              itemValue second `shouldBe` value
          _ ->
            expectationFailure ("unexpected batch results: " <> show results)

    it "lastPutWins: keeps the last put of one key in a batch" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["test"]
            firstValue = object ["value" .= (1 :: Int)]
            secondValue = object ["value" .= (2 :: Int)]
        results <-
          expectRight
            =<< storeBatch
              interface
              [ OpPut (defaultPutOp namespace "key" firstValue)
              , OpPut (defaultPutOp namespace "key" secondValue)
              ]
        results `shouldBe` [ResultItems [], ResultItems []]
        found <- expectItem =<< storeGet interface namespace "key" Nothing
        itemValue found `shouldBe` secondValue
        rowCount <- countRows connection
        rowCount `shouldBe` 1

-- | Count the rows the store table holds.
countRows :: Connection -> IO Int
countRows connection = do
  counts <- query_ connection "SELECT COUNT(*) FROM store" :: IO [Only Int]
  pure $ case counts of
    Only count : _ -> count
    [] -> 0

-- | Unwrap a successful store result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"

-- | Unwrap a get that found an item or fail the test.
expectItem :: Either StoreError (Maybe Item) -> IO Item
expectItem result = do
  found <- expectRight result
  case found of
    Just item -> pure item
    Nothing ->
      expectationFailure "expected an item, got nothing"
        >> fail "unreachable after expectationFailure"

-- | The time the fixed clock reports.
fixedTime :: UTCTime
fixedTime = posixSecondsToUTCTime 1700000000

-- | Options whose clock reports 'fixedTime'.
fixedClockOptions :: SqliteOptions
fixedClockOptions =
  defaultSqliteOptions
    { sqliteOptionsClock = StoreClock {currentTime = pure fixedTime}
    }

-- | An index configuration whose embedding function is never called by the
-- set-up; only its presence enables the vector migrations.
indexConfiguration :: IndexConfig
indexConfiguration =
  IndexConfig
    { indexDims = 2
    , indexEmbed = \texts -> pure (map (const [1, 0]) texts)
    , indexFields = ["$"]
    }
