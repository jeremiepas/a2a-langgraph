module LangGraph.Store.SqliteStoreSpec (spec) where

import Control.Concurrent (threadDelay)
import Data.Aeson (object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, addUTCTime)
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
  , SearchItem (..)
  , SearchQuery (..)
  , Store (..)
  , StoreError (..)
  , TTLConfig (..)
  , defaultGetOp
  , defaultNamespacesQuery
  , defaultPutOp
  , defaultSearchQuery
  , namespacesDepth
  , namespacesLimit
  , namespacesOffset
  , namespacesPrefix
  , namespacesSuffix
  , storeDelete
  , storeGet
  , storeListNamespaces
  , storePut
  , storeSearch
  )
import LangGraph.Store.Sqlite
  ( SqliteOptions (..)
  , SqliteStore (..)
  , StoreClock (..)
  , defaultSqliteOptions
  , newSqliteStore
  , sqliteSetup
  , sqliteSweepTTL
  , startTTLSweeper
  , stopTTLSweeper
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

  describe "search" $ do
    it "plainSearchHasNoScore: returns a result without a score when there is no query" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["users"]
            value = object ["theme" .= ("dark" :: Text)]
        expectRight
          =<< storePut interface namespace "prefs" value IndexDefault Nothing
        results <- expectRight =<< storeSearch interface namespace defaultSearchQuery
        case results of
          [result] -> do
            searchItemNamespace result `shouldBe` namespace
            searchItemKey result `shouldBe` "prefs"
            searchItemValue result `shouldBe` value
            searchItemScore result `shouldBe` Nothing
          _ -> expectationFailure ("expected one plain result, got " <> show results)

    it "searchPaginationReproducesFullListing: concatenates search pages into the full listing" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            searchNamespace = Namespace ["a"]
            populated =
              [ Namespace ["a"]
              , Namespace ["a", "b"]
              , Namespace ["a", "c", "d"]
              , Namespace ["ab"]
              ]
            matches = take 3 populated
            put namespace index =
              expectRight
                =<< storePut
                  interface
                  namespace
                  ("item" <> Text.pack (show (index :: Int)))
                  (object ["index" .= index])
                  IndexDefault
                  Nothing
        mapM_ (\namespace -> mapM_ (put namespace) [0 .. 6]) populated

        full <-
          expectRight
            =<< storeSearch
              interface
              searchNamespace
              defaultSearchQuery {queryLimit = 100}
        length full `shouldBe` 21
        Set.fromList (map searchItemNamespace full)
          `shouldBe` Set.fromList matches
        map searchItemNamespace full
          `shouldBe` concatMap (replicate 7) matches
        let keys = ["item" <> Text.pack (show (index :: Int)) | index <- [0 .. 6]]
        map searchItemKey full `shouldBe` concatMap (const keys) matches

        pages <-
          mapM
            ( \offset ->
                expectRight
                  =<< storeSearch
                    interface
                    searchNamespace
                    defaultSearchQuery {queryLimit = 4, queryOffset = offset}
            )
            [0, 4 .. 20]
        concat pages `shouldBe` full

    it "defaultSearchLimitAndEmptyPrefix: uses the default limit and an unconstrained empty prefix" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        mapM_
          ( \index ->
              expectRight
                =<< storePut
                  interface
                  (Namespace ["a"])
                  ("item" <> Text.pack (show (index :: Int)))
                  (object ["index" .= index])
                  IndexDefault
                  Nothing
          )
          [0 .. 20]
        limited <-
          expectRight =<< storeSearch interface (Namespace ["a"]) defaultSearchQuery
        length limited `shouldBe` 10

        withConnection ":memory:" $ \otherConnection -> do
          otherStore <- newSqliteStore otherConnection defaultSqliteOptions
          let otherInterface = sqliteStore otherStore
          expectRight
            =<< storePut
              otherInterface
              (Namespace ["a"])
              "one"
              (object ["n" .= (1 :: Int)])
              IndexDefault
              Nothing
          expectRight
            =<< storePut
              otherInterface
              (Namespace ["b", "c"])
              "two"
              (object ["n" .= (2 :: Int)])
              IndexDefault
              Nothing
          everywhere <-
            expectRight
              =<< storeSearch
                otherInterface
                (Namespace [])
                defaultSearchQuery {queryLimit = 100}
          length everywhere `shouldBe` 2

    it "filterAndPaginationCompose: composes a filter with the limit and the offset" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["a"]
            put index =
              expectRight
                =<< storePut
                  interface
                  namespace
                  ("item" <> Text.pack (show (index :: Int)))
                  (object ["even" .= even index, "index" .= index])
                  IndexDefault
                  Nothing
        mapM_ put [0 .. 9]

        let evenFilter = object ["even" .= True]
        full <-
          expectRight
            =<< storeSearch
              interface
              namespace
              defaultSearchQuery {queryLimit = 100, queryFilter = Just evenFilter}
        length full `shouldBe` 5
        page <-
          expectRight
            =<< storeSearch
              interface
              namespace
              defaultSearchQuery
                { queryLimit = 3
                , queryOffset = 2
                , queryFilter = Just evenFilter
                }
        page `shouldBe` take 3 (drop 2 full)

    it "searchFiltersExactArraysAndNumericOperators: keeps only the items that match" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["docs"]
            put key value =
              expectRight
                =<< storePut interface namespace key value IndexDefault Nothing
            searchWith filterValue =
              expectRight
                =<< storeSearch
                  interface
                  namespace
                  defaultSearchQuery {queryFilter = Just filterValue, queryLimit = 100}
        put
          "doc1"
          ( object
              [ "author" .= ("Alice" :: Text)
              , "tags" .= (["draft"] :: [Text])
              , "score" .= (4.5 :: Double)
              , "meta" .= object ["level" .= (1 :: Int)]
              ]
          )
        put
          "doc2"
          ( object
              [ "author" .= ("Bob" :: Text)
              , "tags" .= (["final"] :: [Text])
              , "score" .= (3.0 :: Double)
              , "meta" .= object ["level" .= (2 :: Int)]
              ]
          )
        put
          "doc3"
          ( object
              [ "author" .= ("Alice" :: Text)
              , "tags" .= (["draft"] :: [Text])
              , "score" .= (4.0 :: Double)
              , "color" .= ("green" :: Text)
              ]
          )
        put
          "doc4"
          ( object
              [ "author" .= ("Carol" :: Text)
              , "tags" .= (["final"] :: [Text])
              , "score" .= (3.5 :: Double)
              ]
          )
        put
          "doc5"
          ( object
              [ "author" .= ("Dave" :: Text)
              , "tags" .= (["draft"] :: [Text])
              , "score" .= (3.2 :: Double)
              ]
          )

        exact <- searchWith (object ["author" .= ("Alice" :: Text)])
        map searchItemKey exact `shouldBe` ["doc1", "doc3"]
        nested <- searchWith (object ["meta" .= object ["level" .= (1 :: Int)]])
        map searchItemKey nested `shouldBe` ["doc1"]
        arrays <- searchWith (object ["tags" .= (["draft"] :: [Text])])
        map searchItemKey arrays `shouldBe` ["doc1", "doc3", "doc5"]
        greater <- searchWith (object ["score" .= object ["$gt" .= (3.2 :: Double)]])
        map searchItemKey greater `shouldBe` ["doc1", "doc3", "doc4"]
        green <-
          searchWith
            ( object
                [ "score" .= object ["$gte" .= (4.0 :: Double)]
                , "color" .= ("green" :: Text)
                ]
            )
        map searchItemKey green `shouldBe` ["doc3"]

    it "unknownFilterOperatorRejected: fails a search that uses an unknown operator" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        result <-
          storeSearch
            interface
            (Namespace ["docs"])
            defaultSearchQuery
              { queryFilter = Just (object ["score" .= object ["$foo" .= (1 :: Int)]])
              }
        shouldBeFilterError result

  describe "namespace matching" $ do
    it "prefixStopsAtLabelBoundary: does not let the prefix foo match foobar or foo2" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespaces =
              [ Namespace ["foo"]
              , Namespace ["foo", "child"]
              , Namespace ["foo", "child", "deep"]
              , Namespace ["foobar"]
              , Namespace ["foobar", "baz"]
              , Namespace ["foo2"]
              ]
        mapM_ (putOne interface) namespaces
        found <-
          expectRight
            =<< storeSearch
              interface
              (Namespace ["foo"])
              defaultSearchQuery {queryLimit = 100}
        length found `shouldBe` 3
        Set.fromList (map searchItemNamespace found)
          `shouldBe` Set.fromList
            [ Namespace ["foo"]
            , Namespace ["foo", "child"]
            , Namespace ["foo", "child", "deep"]
            ]
        none <-
          expectRight
            =<< storeSearch
              interface
              (Namespace ["fo"])
              defaultSearchQuery {queryLimit = 100}
        none `shouldBe` []

    it "matchingIsCaseSensitive: searches only the namespace whose labels match the case" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        mapM_ (putOne interface) [Namespace ["Foo"], Namespace ["foo"]]
        found <-
          expectRight
            =<< storeSearch
              interface
              (Namespace ["foo"])
              defaultSearchQuery {queryLimit = 100}
        map searchItemNamespace found `shouldBe` [Namespace ["foo"]]

    it "metacharactersAreLiteral: matches an underscore literally in a search prefix" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        mapM_
          (putOne interface)
          [ Namespace ["user_1"]
          , Namespace ["user_1", "child"]
          , Namespace ["userX1"]
          ]
        found <-
          expectRight
            =<< storeSearch
              interface
              (Namespace ["user_1"])
              defaultSearchQuery {queryLimit = 100}
        Set.fromList (map searchItemNamespace found)
          `shouldBe` Set.fromList
            [Namespace ["user_1"], Namespace ["user_1", "child"]]

    it "suffixAlignsToWholeLabels: matches a suffix only on whole labels" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        mapM_
          (putOne interface)
          [ Namespace ["uid", "users", "alice"]
          , Namespace ["uid", "users", "malice"]
          , Namespace ["uid", "a", "b", "alice"]
          ]
        found <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesSuffix = Just ["alice"]}
        found
          `shouldBe` [ Namespace ["uid", "a", "b", "alice"]
                     , Namespace ["uid", "users", "alice"]
                     ]

  describe "listNamespaces" $ do
    it "prefixSuffixAndBoth: lists namespaces by prefix, suffix and both" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespaces =
              [ Namespace ["a", "b", "c"]
              , Namespace ["a", "b", "d", "e"]
              , Namespace ["a", "b", "d", "i"]
              , Namespace ["a", "b", "f"]
              , Namespace ["a", "c", "f"]
              , Namespace ["b", "a", "f"]
              , Namespace ["users", "123"]
              , Namespace ["users", "456", "settings"]
              , Namespace ["admin", "users", "789"]
              ]
        mapM_ (putOne interface) namespaces
        listedPrefixAB <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesPrefix = Just ["a", "b"]}
        listedPrefixAB
          `shouldBe` [ Namespace ["a", "b", "c"]
                     , Namespace ["a", "b", "d", "e"]
                     , Namespace ["a", "b", "d", "i"]
                     , Namespace ["a", "b", "f"]
                     ]
        listedSuffixF <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesSuffix = Just ["f"]}
        listedSuffixF
          `shouldBe` [ Namespace ["a", "b", "f"]
                     , Namespace ["a", "c", "f"]
                     , Namespace ["b", "a", "f"]
                     ]
        listedBoth <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery
                { namespacesPrefix = Just ["a"]
                , namespacesSuffix = Just ["f"]
                }
        listedBoth
          `shouldBe` [ Namespace ["a", "b", "f"]
                     , Namespace ["a", "c", "f"]
                     ]

    it "wildcardMatchesOneLabel: matches exactly one label with the wildcard" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespaces =
              [ Namespace ["users", "123"]
              , Namespace ["users", "456"]
              , Namespace ["users", "789", "settings"]
              , Namespace ["admin", "users", "789"]
              , Namespace ["guests", "123"]
              , Namespace ["guests", "456", "preferences"]
              ]
        mapM_ (putOne interface) namespaces
        prefixUsersStar <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesPrefix = Just ["users", "*"]}
        prefixUsersStar
          `shouldBe` [ Namespace ["users", "123"]
                     , Namespace ["users", "456"]
                     , Namespace ["users", "789", "settings"]
                     ]
        suffixStarPreferences <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesSuffix = Just ["*", "preferences"]}
        suffixStarPreferences
          `shouldBe` [Namespace ["guests", "456", "preferences"]]

    it "maxDepthTruncatesAndDedupes: truncates every result and removes the duplicates" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespaces =
              [ Namespace ["a", "b", "c", "d"]
              , Namespace ["a", "b", "c", "e"]
              , Namespace ["a", "b", "f"]
              , Namespace ["a", "g"]
              , Namespace ["h", "i", "j", "k"]
              ]
        mapM_ (putOne interface) namespaces
        truncated <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery {namespacesDepth = Just 2}
        truncated
          `shouldBe` [ Namespace ["a", "b"]
                     , Namespace ["a", "g"]
                     , Namespace ["h", "i"]
                     ]

    it "listingPagination: follows the sorted order with the limit and the offset" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespaces =
              [ Namespace ["a", "b", "c"]
              , Namespace ["a", "b", "d", "e"]
              , Namespace ["a", "b", "d", "i"]
              , Namespace ["a", "b", "f"]
              ]
        mapM_ (putOne interface) namespaces
        limited <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery
                { namespacesPrefix = Just ["a", "b"]
                , namespacesLimit = 2
                }
        limited
          `shouldBe` [ Namespace ["a", "b", "c"]
                     , Namespace ["a", "b", "d", "e"]
                     ]
        offset <-
          expectRight
            =<< storeListNamespaces
              interface
              defaultNamespacesQuery
                { namespacesPrefix = Just ["a", "b"]
                , namespacesOffset = 2
                }
        offset
          `shouldBe` [ Namespace ["a", "b", "d", "i"]
                     , Namespace ["a", "b", "f"]
                     ]

    it "emptyStoreListsNothing: lists no namespace on a store that holds no item" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
        namespaces <-
          expectRight =<< storeListNamespaces interface defaultNamespacesQuery
        namespaces `shouldBe` []

  describe "time to live" $ do
    it "defaultTTLExpires: a sweep deletes 0 then the item that used the default TTL" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 1)) False)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        firstSweep <- sqliteSweepTTL store
        firstSweep `shouldBe` 0
        readable <- expectRight =<< storeGet interface namespace "item" (Just False)
        readable `shouldSatisfy` isJust
        advanceClock clock 2
        secondSweep <- sqliteSweepTTL store
        secondSweep `shouldBe` 1
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldBe` Nothing

    it "sweepCountsAndDeletes: returns 0 then 2 and deletes the expired rows" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 1)) False)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        mapM_
          ( \key ->
              expectRight
                =<< storePut
                  interface
                  namespace
                  key
                  (object ["key" .= key])
                  IndexDefault
                  Nothing
          )
          ["one", "two"]
        firstSweep <- sqliteSweepTTL store
        firstSweep `shouldBe` 0
        bothReadable <-
          mapM
            (\key -> expectRight =<< storeGet interface namespace key (Just False))
            ["one", "two"]
        bothReadable `shouldSatisfy` all isJust
        advanceClock clock 2
        secondSweep <- sqliteSweepTTL store
        secondSweep `shouldBe` 2
        bothGone <-
          mapM
            (\key -> expectRight =<< storeGet interface namespace key (Just False))
            ["one", "two"]
        bothGone `shouldBe` [Nothing, Nothing]

    it "perItemTTLOverridesDefault: uses a per-item TTL over the default and keeps ttl = Nothing forever" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 5)) False)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
            put key ttl =
              expectRight
                =<< storePut
                  interface
                  namespace
                  key
                  (object ["key" .= key])
                  IndexDefault
                  ttl
        put "explicit" (Just (Just (secondsToMinutes 1)))
        put "default" Nothing
        put "forever" (Just Nothing)

        advanceClock clock 2
        firstSweep <- sqliteSweepTTL store
        firstSweep `shouldBe` 1
        explicit <- expectRight =<< storeGet interface namespace "explicit" (Just False)
        explicit `shouldBe` Nothing
        defaultItem <- expectRight =<< storeGet interface namespace "default" (Just False)
        defaultItem `shouldSatisfy` isJust
        forever <- expectRight =<< storeGet interface namespace "forever" (Just False)
        forever `shouldSatisfy` isJust

        advanceClock clock 4
        secondSweep <- sqliteSweepTTL store
        secondSweep `shouldBe` 1
        defaultAfter <- expectRight =<< storeGet interface namespace "default" (Just False)
        defaultAfter `shouldBe` Nothing
        foreverAfter <- expectRight =<< storeGet interface namespace "forever" (Just False)
        foreverAfter `shouldSatisfy` isJust

    it "readRefreshesExpiry: a get moves the expiry to the current time plus the TTL" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 1)) True)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        advanceClock clock 0.5
        refreshed <- expectRight =<< storeGet interface namespace "item" (Just True)
        refreshed `shouldSatisfy` isJust
        advanceClock clock 0.5
        swept <- sqliteSweepTTL store
        swept `shouldBe` 0
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldSatisfy` isJust

    it "searchRefreshesExpiry: a search moves the expiry of its returned items" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 1)) True)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        advanceClock clock 0.5
        results <-
          expectRight
            =<< storeSearch
              interface
              namespace
              defaultSearchQuery {queryRefresh = Just True}
        length results `shouldBe` 1
        advanceClock clock 0.5
        swept <- sqliteSweepTTL store
        swept `shouldBe` 0
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldSatisfy` isJust

    it "noExplicitTTLNeverExpires: stores a null TTL and a null expiry for ttl = Nothing" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 1)) False)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            (Just Nothing)
        advanceClock clock 10
        swept <- sqliteSweepTTL store
        swept `shouldBe` 0
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldSatisfy` isJust

    it "putWritesTTLColumns: writes the per-item, default and absent TTL and expiry columns" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 5)) False)
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "default"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        expectRight
          =<< storePut
            interface
            namespace
            "explicit"
            (object ["n" .= (2 :: Int)])
            IndexDefault
            (Just (Just (secondsToMinutes 1)))
        expectRight
          =<< storePut
            interface
            namespace
            "never"
            (object ["n" .= (3 :: Int)])
            IndexDefault
            (Just Nothing)
        rows <-
          query_
            connection
            "SELECT key, ttl_minutes, expires_at FROM store ORDER BY key" ::
            IO [(Text, Maybe Double, Maybe Text)]
        rows
          `shouldBe` [ ( "default"
                       , Just (secondsToMinutes 5)
                       , Just (expiryAt (secondsToMinutes 5))
                       )
                     , ( "explicit"
                       , Just (secondsToMinutes 1)
                       , Just (expiryAt (secondsToMinutes 1))
                       )
                     , ("never", Nothing, Nothing)
                     ]

    it "backgroundSweeperDeletes: deletes an expired item at its interval and stops" $
      withConnection ":memory:" $ \connection -> do
        clock <- newFakeClock fixedTime
        store <-
          newSqliteStore
            connection
            (ttlOptions clock (Just (secondsToMinutes 2)) False)
        sweeper <- startTTLSweeper store (Just 1)
        case sweeper of
          Just _ -> pure ()
          Nothing -> expectationFailure "expected a running sweeper"
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        before <- expectRight =<< storeGet interface namespace "item" (Just False)
        before `shouldSatisfy` isJust

        advanceClock clock 4
        deleted <- waitUntil 300 $ do
          found <- expectRight =<< storeGet interface namespace "item" (Just False)
          pure (found == Nothing)
        deleted `shouldBe` True

        stopTTLSweeper store
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldBe` Nothing

    it "noTTLConfigNoSweeper: returns no sweeper and deletes nothing without a TTL configuration" $
      withConnection ":memory:" $ \connection -> do
        store <- newSqliteStore connection defaultSqliteOptions
        let interface = sqliteStore store
            namespace = Namespace ["ttl"]
        expectRight
          =<< storePut
            interface
            namespace
            "item"
            (object ["n" .= (1 :: Int)])
            IndexDefault
            Nothing
        sweeper <- startTTLSweeper store (Just 1)
        case sweeper of
          Nothing -> pure ()
          Just _ -> expectationFailure "expected no sweeper without a TTL configuration"
        stopTTLSweeper store
        after <- expectRight =<< storeGet interface namespace "item" (Just False)
        after `shouldSatisfy` isJust

-- | Store one item at the namespace under a fixed key and value.
putOne :: Store -> Namespace -> IO ()
putOne interface namespace =
  expectRight
    =<< storePut
      interface
      namespace
      "item"
      (object ["key" .= ("stored" :: Text)])
      IndexDefault
      Nothing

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

-- | Poll an action until it reports success or the attempts run out.
waitUntil :: Int -> IO Bool -> IO Bool
waitUntil attempts action
  | attempts <= 0 = action
  | otherwise = do
      done <- action
      if done
        then pure True
        else threadDelay 10000 >> waitUntil (attempts - 1) action

-- | Unwrap a get that found an item or fail the test.
expectItem :: Either StoreError (Maybe Item) -> IO Item
expectItem result = do
  found <- expectRight result
  case found of
    Just item -> pure item
    Nothing ->
      expectationFailure "expected an item, got nothing"
        >> fail "unreachable after expectationFailure"

-- | Assert that a search failed with the filter error.
shouldBeFilterError :: Either StoreError a -> IO ()
shouldBeFilterError result =
  case result of
    Left StoreFilterError {} -> pure ()
    Left other ->
      expectationFailure ("expected a filter error, got " <> show other)
    Right _ ->
      expectationFailure "expected a filter error, got a successful search"

-- | The time the fixed clock reports.
fixedTime :: UTCTime
fixedTime = posixSecondsToUTCTime 1700000000

-- | Options whose clock reports 'fixedTime'.
fixedClockOptions :: SqliteOptions
fixedClockOptions =
  defaultSqliteOptions
    { sqliteOptionsClock = StoreClock {currentTime = pure fixedTime}
    }

-- | Create a clock whose time the test moves by hand.
newFakeClock :: UTCTime -> IO (IORef UTCTime)
newFakeClock = newIORef

-- | Move a fake clock forward by a number of seconds.
advanceClock :: IORef UTCTime -> Double -> IO ()
advanceClock clock seconds =
  modifyIORef' clock (addUTCTime (realToFrac seconds))

-- | Options whose clock reads the fake clock and whose time-to-live
-- configuration carries a default in minutes and a refresh flag.
ttlOptions :: IORef UTCTime -> Maybe Double -> Bool -> SqliteOptions
ttlOptions clock defaultMinutes refresh =
  defaultSqliteOptions
    { sqliteOptionsTTL =
        Just
          TTLConfig
            { refreshOnRead = refresh
            , omitExpired = False
            , defaultTTL = defaultMinutes
            , sweepIntervalMinutes = Just 5
            }
    , sqliteOptionsClock = StoreClock {currentTime = readIORef clock}
    }

-- | Convert a number of seconds to the minutes a time to live uses.
secondsToMinutes :: Double -> Double
secondsToMinutes = (/ 60)

-- | The expiry text a time to live in minutes produces at 'fixedTime'.
expiryAt :: Double -> Text
expiryAt minutes =
  formatTimestamp (addUTCTime (realToFrac (minutes * 60)) fixedTime)

-- | An index configuration whose embedding function is never called by the
-- set-up; only its presence enables the vector migrations.
indexConfiguration :: IndexConfig
indexConfiguration =
  IndexConfig
    { indexDims = 2
    , indexEmbed = \texts -> pure (map (const [1, 0]) texts)
    , indexFields = ["$"]
    }
