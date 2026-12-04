module LangGraph.Store.StoreInterfaceSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.SQLite.Simple (withConnection)
import LangGraph.Store.Base
  ( IndexSpec (..)
  , Item (..)
  , Namespace (..)
  , Op (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchOp (..)
  , SearchQuery (..)
  , Store (..)
  , StoreError (..)
  , defaultGetOp
  , defaultListNamespacesOp
  , defaultNamespacesQuery
  , defaultPutOp
  , defaultSearchOp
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
import LangGraph.Store.Memory (MemoryStore (..), newMemoryStore)
import LangGraph.Store.Sqlite (defaultSqliteOptions, newSqliteStore, sqliteStore)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The shared store-interface scenarios.
--
-- Every scenario runs once against an in-memory store and once against a SQLite
-- store in @:memory:@, with exactly the same expectations for both backends.
spec :: Spec
spec = do
  sharedScenarios "memory store" withMemoryBackend
  sharedScenarios "sqlite store" withSqliteBackend

-- | Run every shared scenario against one backend.
sharedScenarios :: String -> ((Store -> IO ()) -> IO ()) -> Spec
sharedScenarios name withBackend = describe name $ do
  it "Written item comes back unchanged: returns the namespace, key, value and timestamps" $
    withBackend $ \store -> do
      let namespace = Namespace ["users", "123"]
          value = object ["theme" .= ("dark" :: Text)]
      expectRight
        =<< storePut store namespace "prefs" value IndexDefault Nothing
      written <- expectItem =<< storeGet store namespace "prefs" Nothing
      itemNamespace written `shouldBe` namespace
      itemKey written `shouldBe` "prefs"
      itemValue written `shouldBe` value
      itemCreatedAt written `shouldSatisfy` (> posixSecondsToUTCTime 0)
      itemUpdatedAt written `shouldSatisfy` (>= itemCreatedAt written)

  it "Search result without a query has no score: returns a result without a score when there is no query" $
    withBackend $ \store -> do
      let namespace = Namespace ["users"]
          value = object ["theme" .= ("dark" :: Text)]
      expectRight
        =<< storePut store namespace "prefs" value IndexDefault Nothing
      results <- expectRight =<< storeSearch store namespace defaultSearchQuery
      case results of
        [result] -> do
          searchItemNamespace result `shouldBe` namespace
          searchItemKey result `shouldBe` "prefs"
          searchItemValue result `shouldBe` value
          searchItemScore result `shouldBe` Nothing
        _ -> expectationFailure ("expected one plain result, got " <> show results)

  it "Invalid labels are rejected by every operation: rejects invalid labels without changing data" $
    withBackend $ \store -> do
      let namespace = Namespace ["foo", "bar"]
          key = "key"
          original = object ["original" .= True]
          invalidNamespaces =
            [ Namespace ["foo.bar"]
            , Namespace ["foo\0bar"]
            , Namespace [""]
            ]
      expectRight
        =<< storePut store namespace key original IndexDefault Nothing
      mapM_ (rejectLabels store) invalidNamespaces
      shouldBeNamespaceError
        =<< storePut store (Namespace []) "key" original IndexDefault Nothing
      unchanged <- expectItem =<< storeGet store namespace key Nothing
      itemValue unchanged `shouldBe` original

  it "Put rejects the reserved root label but other operations accept it: rejects langgraph at the root but accepts it later" $
    withBackend $ \store -> do
      let value = object ["theme" .= ("dark" :: Text)]
          reserved = Namespace ["langgraph", "foo"]
          allowed = Namespace ["foo", "langgraph", "foo"]
      shouldBeNamespaceError
        =<< storePut store reserved "key" value IndexDefault Nothing
      notStored <- expectRight =<< storeGet store reserved "key" Nothing
      notStored `shouldBe` Nothing
      expectRight
        =<< storePut store allowed "key" value IndexDefault Nothing
      found <- expectItem =<< storeGet store allowed "key" Nothing
      itemValue found `shouldBe` value
      results <- expectRight =<< storeSearch store allowed defaultSearchQuery
      map searchItemKey results `shouldBe` ["key"]

  it "Delete accepts langgraph and the root: deletes at langgraph as a no-op and removes an allowed item" $
    withBackend $ \store -> do
      let value = object ["theme" .= ("dark" :: Text)]
          reserved = Namespace ["langgraph", "foo"]
          allowed = Namespace ["foo", "langgraph", "foo"]
      shouldBeNamespaceError
        =<< storePut store reserved "key" value IndexDefault Nothing
      expectRight =<< storeDelete store reserved "key"
      expectRight
        =<< storePut store allowed "key" value IndexDefault Nothing
      expectRight =<< storeDelete store allowed "key"
      removed <- expectRight =<< storeGet store allowed "key" Nothing
      removed `shouldBe` Nothing
      expectRight =<< storeDelete store (Namespace []) "key"

  it "Missing key and other namespace return nothing: keeps a key invisible in another namespace and for a missing key" $
    withBackend $ \store -> do
      let documents = Namespace ["test", "documents"]
          otherDocuments = Namespace ["test", "other_documents"]
      expectRight
        =<< storePut
          store
          documents
          "doc1"
          (object ["title" .= ("First" :: Text)])
          IndexDefault
          Nothing
      otherNamespace <- expectRight =<< storeGet store otherDocuments "doc1" Nothing
      otherNamespace `shouldBe` Nothing
      missingKey <- expectRight =<< storeGet store documents "doc2" Nothing
      missingKey `shouldBe` Nothing

  it "Put replaces and delete removes: replaces the value and deletes the item" $
    withBackend $ \store -> do
      let namespace = Namespace ["test", "documents"]
          key = "doc1"
          firstValue = object ["title" .= ("First" :: Text)]
          updatedValue = object ["title" .= ("Updated" :: Text)]
      expectRight
        =<< storePut store namespace key firstValue IndexDefault Nothing
      expectRight
        =<< storePut store namespace key updatedValue IndexDefault Nothing
      replaced <- expectItem =<< storeGet store namespace key Nothing
      itemValue replaced `shouldBe` updatedValue
      results <-
        expectRight
          =<< storeSearch
            store
            namespace
            defaultSearchQuery {queryLimit = 100}
      length results `shouldBe` 1
      map searchItemValue results `shouldBe` [updatedValue]
      expectRight =<< storeDelete store namespace key
      removed <- expectRight =<< storeGet store namespace key Nothing
      removed `shouldBe` Nothing
      afterDelete <-
        expectRight
          =<< storeSearch
            store
            namespace
            defaultSearchQuery {queryLimit = 100}
      afterDelete `shouldBe` []

  it "Five operations return five results in order: returns one result per operation at the same position" $
    withBackend $ \store -> do
      let firstNamespace = Namespace ["test", "foo"]
          secondNamespace = Namespace ["test", "bar"]
          firstValue = object ["data" .= ("value1" :: Text)]
          secondValue = object ["data" .= ("value2" :: Text)]
      expectRight
        =<< storePut
          store
          firstNamespace
          "key1"
          firstValue
          IndexDefault
          Nothing
      results <-
        expectRight
          =<< storeBatch
            store
            [ OpGet (defaultGetOp firstNamespace "key1")
            , OpPut (defaultPutOp secondNamespace "key2" secondValue)
            , OpSearch
                ( (defaultSearchOp (Namespace ["test"]))
                    { searchFilter = Just (object ["data" .= ("value1" :: Text)])
                    , searchLimit = 100
                    }
                )
            , OpListNamespaces defaultListNamespacesOp
            , OpGet (defaultGetOp (Namespace ["test"]) "key3")
            ]
      case results of
        [ ResultItem (Just first)
          , ResultItems []
          , ResultItems found
          , ResultNamespaces namespaces
          , ResultItem Nothing
          ] -> do
            itemKey first `shouldBe` "key1"
            itemNamespace first `shouldBe` firstNamespace
            itemValue first `shouldBe` firstValue
            case found of
              [result] -> do
                searchItemKey result `shouldBe` "key1"
                searchItemNamespace result `shouldBe` firstNamespace
                searchItemValue result `shouldBe` firstValue
                searchItemScore result `shouldBe` Nothing
              _ -> expectationFailure ("expected one filtered result, got " <> show found)
            namespaces
              `shouldBe` [Namespace ["test", "bar"], Namespace ["test", "foo"]]
        _ -> expectationFailure ("unexpected batch results: " <> show results)

  it "The last put of one key wins: keeps the last put of one key in a batch" $
    withBackend $ \store -> do
      let namespace = Namespace ["test"]
          firstValue = object ["value" .= (1 :: Int)]
          secondValue = object ["value" .= (2 :: Int)]
      results <-
        expectRight
          =<< storeBatch
            store
            [ OpPut (defaultPutOp namespace "key" firstValue)
            , OpPut (defaultPutOp namespace "key" secondValue)
            , OpGet (defaultGetOp namespace "key")
            ]
      case results of
        [ResultItems [], ResultItems [], ResultItem (Just found)] ->
          itemValue found `shouldBe` secondValue
        _ -> expectationFailure ("unexpected batch results: " <> show results)

  it "An invalid operation rejects the whole batch: rejects the whole batch when one namespace is invalid" $
    withBackend $ \store -> do
      let validNamespace = Namespace ["valid"]
          originalNamespace = Namespace ["foo", "bar"]
          invalidNamespace = Namespace ["foo.bar"]
          key = "key"
          original = object ["original" .= True]
          changed = object ["changed" .= True]
      expectRight
        =<< storePut store originalNamespace key original IndexDefault Nothing
      result <-
        storeBatch
          store
          [ OpPut (defaultPutOp validNamespace key changed)
          , OpPut (defaultPutOp invalidNamespace key changed)
          ]
      shouldBeNamespaceError result
      notStored <- expectRight =<< storeGet store validNamespace key Nothing
      notStored `shouldBe` Nothing
      unchanged <- expectItem =<< storeGet store originalNamespace key Nothing
      itemValue unchanged `shouldBe` original

  it "The default limit is 10 and an empty prefix matches everything: uses the default limit and matches every namespace" $
    withBackend $ \store -> do
      let namespace = Namespace ["a"]
      mapM_
        ( \index ->
            expectRight
              =<< storePut
                store
                namespace
                ("item" <> Text.pack (show (index :: Int)))
                (object ["index" .= index])
                IndexDefault
                Nothing
        )
        [0 .. 20]
      limited <- expectRight =<< storeSearch store namespace defaultSearchQuery
      length limited `shouldBe` 10
      mapM_
        ( \index ->
            expectRight
              =<< storeDelete store namespace ("item" <> Text.pack (show (index :: Int)))
        )
        [0 .. 20]
      expectRight
        =<< storePut store namespace "one" (object ["n" .= (1 :: Int)]) IndexDefault Nothing
      expectRight
        =<< storePut
          store
          (Namespace ["b", "c"])
          "two"
          (object ["n" .= (2 :: Int)])
          IndexDefault
          Nothing
      everywhere <-
        expectRight =<< storeSearch store (Namespace []) defaultSearchQuery
      length everywhere `shouldBe` 2

  it "Prefix, suffix and both: lists namespaces by prefix, suffix and both" $
    withBackend $ \store -> do
      let namespaces =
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
      mapM_ (\namespace -> putOne store namespace) namespaces
      listedPrefixAB <-
        expectRight
          =<< storeListNamespaces
            store
            (defaultNamespacesQuery {namespacesPrefix = Just ["a", "b"]})
      listedPrefixAB
        `shouldBe` [ Namespace ["a", "b", "c"]
                   , Namespace ["a", "b", "d", "e"]
                   , Namespace ["a", "b", "d", "i"]
                   , Namespace ["a", "b", "f"]
                   ]
      listedSuffixF <-
        expectRight
          =<< storeListNamespaces
            store
            (defaultNamespacesQuery {namespacesSuffix = Just ["f"]})
      listedSuffixF
        `shouldBe` [ Namespace ["a", "b", "f"]
                   , Namespace ["a", "c", "f"]
                   , Namespace ["b", "a", "f"]
                   ]
      listedBoth <-
        expectRight
          =<< storeListNamespaces
            store
            ( defaultNamespacesQuery
                { namespacesPrefix = Just ["a"]
                , namespacesSuffix = Just ["f"]
                }
            )
      listedBoth
        `shouldBe` [ Namespace ["a", "b", "f"]
                   , Namespace ["a", "c", "f"]
                   ]

  it "Wildcard matches one label: matches exactly one label with the wildcard" $
    withBackend $ \store -> do
      let namespaces =
            [ Namespace ["users", "123"]
            , Namespace ["users", "456"]
            , Namespace ["users", "789", "settings"]
            , Namespace ["admin", "users", "789"]
            , Namespace ["guests", "123"]
            , Namespace ["guests", "456", "preferences"]
            ]
      mapM_ (\namespace -> putOne store namespace) namespaces
      listedPrefix <-
        expectRight
          =<< storeListNamespaces
            store
            (defaultNamespacesQuery {namespacesPrefix = Just ["users", "*"]})
      listedPrefix
        `shouldBe` [ Namespace ["users", "123"]
                   , Namespace ["users", "456"]
                   , Namespace ["users", "789", "settings"]
                   ]
      listedSuffix <-
        expectRight
          =<< storeListNamespaces
            store
            (defaultNamespacesQuery {namespacesSuffix = Just ["*", "preferences"]})
      listedSuffix `shouldBe` [Namespace ["guests", "456", "preferences"]]

  it "Maximum depth truncates and removes duplicates: truncates every result and removes the duplicates" $
    withBackend $ \store -> do
      let namespaces =
            [ Namespace ["a", "b", "c", "d"]
            , Namespace ["a", "b", "c", "e"]
            , Namespace ["a", "b", "f"]
            , Namespace ["a", "g"]
            , Namespace ["h", "i", "j", "k"]
            ]
      mapM_ (\namespace -> putOne store namespace) namespaces
      truncated <-
        expectRight
          =<< storeListNamespaces
            store
            (defaultNamespacesQuery {namespacesDepth = Just 2})
      truncated
        `shouldBe` [ Namespace ["a", "b"]
                   , Namespace ["a", "g"]
                   , Namespace ["h", "i"]
                   ]

  it "Limit and offset follow the sorted order: follows the sorted order with the limit and the offset" $
    withBackend $ \store -> do
      let namespaces =
            [ Namespace ["a", "b", "c"]
            , Namespace ["a", "b", "d", "e"]
            , Namespace ["a", "b", "d", "i"]
            , Namespace ["a", "b", "f"]
            ]
      mapM_ (\namespace -> putOne store namespace) namespaces
      limited <-
        expectRight
          =<< storeListNamespaces
            store
            ( defaultNamespacesQuery
                { namespacesPrefix = Just ["a", "b"]
                , namespacesLimit = 2
                }
            )
      limited
        `shouldBe` [ Namespace ["a", "b", "c"]
                   , Namespace ["a", "b", "d", "e"]
                   ]
      offset <-
        expectRight
          =<< storeListNamespaces
            store
            ( defaultNamespacesQuery
                { namespacesPrefix = Just ["a", "b"]
                , namespacesOffset = 2
                }
            )
      offset
        `shouldBe` [ Namespace ["a", "b", "d", "i"]
                   , Namespace ["a", "b", "f"]
                   ]

  it "Empty store: lists no namespace on a store that holds no item" $
    withBackend $ \store -> do
      namespaces <-
        expectRight =<< storeListNamespaces store defaultNamespacesQuery
      namespaces `shouldBe` []

-- | Create one empty in-memory store for a shared scenario.
withMemoryBackend :: (Store -> IO ()) -> IO ()
withMemoryBackend action = do
  store <- newMemoryStore Nothing
  action (memoryStore store)

-- | Create one SQLite store in @:memory:@ for a shared scenario.
withSqliteBackend :: (Store -> IO ()) -> IO ()
withSqliteBackend action =
  withConnection ":memory:" $ \connection -> do
    store <- newSqliteStore connection defaultSqliteOptions
    action (sqliteStore store)

-- | Assert that every read-style operation rejects invalid labels.
rejectLabels :: Store -> Namespace -> IO ()
rejectLabels store namespace = do
  shouldBeNamespaceError =<< storeGet store namespace "key" Nothing
  shouldBeNamespaceError =<< storeSearch store namespace defaultSearchQuery
  shouldBeNamespaceError =<< storeDelete store namespace "key"
  shouldBeNamespaceError
    =<< storeListNamespaces
      store
      (defaultNamespacesQuery {namespacesPrefix = Just (unNamespace namespace)})
  shouldBeNamespaceError
    =<< storeListNamespaces
      store
      (defaultNamespacesQuery {namespacesSuffix = Just (unNamespace namespace)})

-- | Store one item at a namespace under the shared test key and value.
putOne :: Store -> Namespace -> IO ()
putOne store namespace =
  expectRight
    =<< storePut
      store
      namespace
      "item"
      (object ["key" .= ("stored" :: Text)])
      IndexDefault
      Nothing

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

-- | Assert that an operation failed with the namespace error.
shouldBeNamespaceError :: Either StoreError a -> IO ()
shouldBeNamespaceError result =
  case result of
    Left StoreNamespaceError {} -> pure ()
    Left other ->
      expectationFailure ("expected a namespace error, got " <> show other)
    Right _ ->
      expectationFailure "expected a namespace error, got a successful operation"
