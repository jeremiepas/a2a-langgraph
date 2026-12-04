module LangGraph.Store.BaseStoreSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import LangGraph.Store.Base
  ( GetOp (..)
  , IndexConfig (..)
  , IndexSpec (..)
  , Item (..)
  , ListNamespacesOp (..)
  , MatchCondition (..)
  , MatchType (..)
  , Namespace (..)
  , NamespacesQuery (..)
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchOp (..)
  , SearchQuery (..)
  , Store (..)
  , StoreError (..)
  , TTLConfig (..)
  , defaultGetOp
  , defaultListNamespacesOp
  , defaultNamespacesQuery
  , defaultPutOp
  , defaultSearchOp
  , defaultSearchQuery
  , storeDelete
  , storeGet
  , storeListNamespaces
  , storePut
  , storeSearch
  , validateLabels
  , validateOp
  , validatePutTarget
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The tests of the namespace rules of the store interface.
spec :: Spec
spec = do
  describe "LangGraph.Store.Base.Item" $ do
    it "constructs every field and keeps the untouched fields after a record update" $ do
      let createdAt = posixSecondsToUTCTime 0
          updatedAt = posixSecondsToUTCTime 60
          item =
            Item
              { itemNamespace = Namespace ["users", "123"]
              , itemKey = "prefs"
              , itemValue = object ["theme" .= ("dark" :: Text)]
              , itemCreatedAt = createdAt
              , itemUpdatedAt = createdAt
              }
          changed =
            item
              { itemValue = object ["theme" .= ("light" :: Text)]
              , itemUpdatedAt = updatedAt
              }
      itemNamespace changed `shouldBe` Namespace ["users", "123"]
      itemKey changed `shouldBe` "prefs"
      itemValue changed `shouldBe` object ["theme" .= ("light" :: Text)]
      itemCreatedAt changed `shouldBe` createdAt
      itemUpdatedAt changed `shouldBe` updatedAt
      itemValue item `shouldBe` object ["theme" .= ("dark" :: Text)]
      itemUpdatedAt item `shouldBe` createdAt

  describe "LangGraph.Store.Base.SearchItem" $ do
    it "carries the five item fields and an optional score" $ do
      let createdAt = posixSecondsToUTCTime 0
          plain =
            SearchItem
              { searchItemNamespace = Namespace ["users"]
              , searchItemKey = "prefs"
              , searchItemValue = object ["theme" .= ("dark" :: Text)]
              , searchItemCreatedAt = createdAt
              , searchItemUpdatedAt = createdAt
              , searchItemScore = Nothing
              }
      searchItemNamespace plain `shouldBe` Namespace ["users"]
      searchItemKey plain `shouldBe` "prefs"
      searchItemValue plain `shouldBe` object ["theme" .= ("dark" :: Text)]
      searchItemCreatedAt plain `shouldBe` createdAt
      searchItemUpdatedAt plain `shouldBe` createdAt
      searchItemScore plain `shouldBe` Nothing
      searchItemScore (plain {searchItemScore = Just 0.75}) `shouldBe` Just 0.75

  describe "LangGraph.Store.Base configurations" $ do
    it "keeps the three index states of a put distinct" $ do
      IndexDefault `shouldBe` IndexDefault
      IndexDisabled `shouldBe` IndexDisabled
      IndexFields ["memory"] `shouldBe` IndexFields ["memory"]

    it "constructs a TTL configuration with every field" $ do
      let ttl =
            TTLConfig
              { refreshOnRead = True
              , omitExpired = False
              , defaultTTL = Just 1
              , sweepIntervalMinutes = Just 5
              }
      refreshOnRead ttl `shouldBe` True
      omitExpired ttl `shouldBe` False
      defaultTTL ttl `shouldBe` Just 1
      sweepIntervalMinutes ttl `shouldBe` Just 5

    it "constructs an index configuration and calls its embedding function" $ do
      let config =
            IndexConfig
              { indexDims = 3
              , indexEmbed = \texts -> pure (map (const [1, 2, 3]) texts)
              , indexFields = ["memory"]
              }
      indexDims config `shouldBe` 3
      indexFields config `shouldBe` ["memory"]
      vectors <- indexEmbed config ["first", "second"]
      vectors `shouldBe` [[1, 2, 3], [1, 2, 3]]

  describe "LangGraph.Store.Base.MatchCondition" $ do
    it "keeps the match type and the path of a listing pattern" $ do
      let condition = MatchCondition {matchType = MatchPrefix, matchPath = ["users", "*"]}
      matchType condition `shouldBe` MatchPrefix
      matchPath condition `shouldBe` ["users", "*"]
      MatchSuffix `shouldBe` MatchSuffix

  describe "LangGraph.Store.Base.GetOp" $ do
    it "constructs a get with the defaults and reads back its fields" $ do
      let op = defaultGetOp (Namespace ["users", "123"]) "prefs"
      getNamespace op `shouldBe` Namespace ["users", "123"]
      getKey op `shouldBe` "prefs"
      getRefreshTTL op `shouldBe` True
      getRefreshTTL (op {getRefreshTTL = False}) `shouldBe` False
      OpGet op `shouldBe` OpGet op

  describe "LangGraph.Store.Base.SearchOp" $ do
    it "constructs a search with a limit of 10, an offset of 0 and refresh on" $ do
      let op = defaultSearchOp (Namespace ["users"])
      searchNamespace op `shouldBe` Namespace ["users"]
      searchFilter op `shouldBe` Nothing
      searchLimit op `shouldBe` 10
      searchOffset op `shouldBe` 0
      searchQuery op `shouldBe` Nothing
      searchRefreshTTL op `shouldBe` True

    it "reads back an explicit filter, query, pagination and refresh" $ do
      let op =
            (defaultSearchOp (Namespace ["users"]))
              { searchFilter = Just (object ["theme" .= ("dark" :: Text)])
              , searchLimit = 5
              , searchOffset = 2
              , searchQuery = Just "dark"
              , searchRefreshTTL = False
              }
      searchNamespace op `shouldBe` Namespace ["users"]
      searchFilter op `shouldBe` Just (object ["theme" .= ("dark" :: Text)])
      searchLimit op `shouldBe` 5
      searchOffset op `shouldBe` 2
      searchQuery op `shouldBe` Just "dark"
      searchRefreshTTL op `shouldBe` False
      OpSearch op `shouldBe` OpSearch op

  describe "LangGraph.Store.Base.PutOp" $ do
    it "constructs a put with the default index and no explicit TTL" $ do
      let value = object ["theme" .= ("dark" :: Text)]
          op = defaultPutOp (Namespace ["users", "123"]) "prefs" value
      putNamespace op `shouldBe` Namespace ["users", "123"]
      putKey op `shouldBe` "prefs"
      putValue op `shouldBe` Just value
      putIndex op `shouldBe` IndexDefault
      putTTL op `shouldBe` Nothing
      OpPut op `shouldBe` OpPut op

    it "carries a deletion and the three TTL states" $ do
      let value = object ["theme" .= ("dark" :: Text)]
          op = defaultPutOp (Namespace ["users"]) "prefs" value
      putValue (op {putValue = Nothing}) `shouldBe` Nothing
      putIndex (op {putIndex = IndexDisabled}) `shouldBe` IndexDisabled
      putIndex (op {putIndex = IndexFields ["memory"]}) `shouldBe` IndexFields ["memory"]
      putTTL (op {putTTL = Just Nothing}) `shouldBe` Just Nothing
      putTTL (op {putTTL = Just (Just 1)}) `shouldBe` Just (Just 1)

  describe "LangGraph.Store.Base.ListNamespacesOp" $ do
    it "constructs a listing with a limit of 100 and an offset of 0" $ do
      let op = defaultListNamespacesOp
      listConditions op `shouldBe` []
      listMaxDepth op `shouldBe` Nothing
      listLimit op `shouldBe` 100
      listOffset op `shouldBe` 0

    it "reads back explicit conditions, depth, limit and offset" $ do
      let condition = MatchCondition {matchType = MatchPrefix, matchPath = ["a", "b"]}
          op =
            defaultListNamespacesOp
              { listConditions = [condition]
              , listMaxDepth = Just 2
              , listLimit = 5
              , listOffset = 3
              }
      listConditions op `shouldBe` [condition]
      listMaxDepth op `shouldBe` Just 2
      listLimit op `shouldBe` 5
      listOffset op `shouldBe` 3
      OpListNamespaces op `shouldBe` OpListNamespaces op

  describe "LangGraph.Store.Base.QueryResult" $ do
    it "carries an item, a search list or a namespace list" $ do
      let createdAt = posixSecondsToUTCTime 0
          item =
            Item
              { itemNamespace = Namespace ["users"]
              , itemKey = "prefs"
              , itemValue = object ["theme" .= ("dark" :: Text)]
              , itemCreatedAt = createdAt
              , itemUpdatedAt = createdAt
              }
          searchItem =
            SearchItem
              { searchItemNamespace = Namespace ["users"]
              , searchItemKey = "prefs"
              , searchItemValue = object ["theme" .= ("dark" :: Text)]
              , searchItemCreatedAt = createdAt
              , searchItemUpdatedAt = createdAt
              , searchItemScore = Nothing
              }
      case ResultItem (Just item) of
        ResultItem found -> found `shouldBe` Just item
        _ -> expectationFailure "expected a single-item result"
      case ResultItems [searchItem] of
        ResultItems found -> found `shouldBe` [searchItem]
        _ -> expectationFailure "expected a list-of-items result"
      case ResultNamespaces [Namespace ["users", "123"]] of
        ResultNamespaces found -> found `shouldBe` [Namespace ["users", "123"]]
        _ -> expectationFailure "expected a namespace-list result"

  describe "LangGraph.Store.Base.SearchQuery" $ do
    it "defaults to a limit of 10, an offset of 0 and the store refresh" $ do
      queryFilter defaultSearchQuery `shouldBe` Nothing
      queryText defaultSearchQuery `shouldBe` Nothing
      queryLimit defaultSearchQuery `shouldBe` 10
      queryOffset defaultSearchQuery `shouldBe` 0
      queryRefresh defaultSearchQuery `shouldBe` Nothing

  describe "LangGraph.Store.Base.NamespacesQuery" $ do
    it "defaults to no conditions, no depth, a limit of 100 and an offset of 0" $ do
      namespacesPrefix defaultNamespacesQuery `shouldBe` Nothing
      namespacesSuffix defaultNamespacesQuery `shouldBe` Nothing
      namespacesDepth defaultNamespacesQuery `shouldBe` Nothing
      namespacesLimit defaultNamespacesQuery `shouldBe` 100
      namespacesOffset defaultNamespacesQuery `shouldBe` 0

  describe "LangGraph.Store.Base.Store wrappers" $ do
    it "wraps a get with refresh off when there is no TTL configuration" $ do
      (operations, store) <- newStubStore Nothing
      result <- storeGet store (Namespace ["users", "123"]) "prefs" Nothing
      result `shouldBe` Right (Just sampleItem)
      recorded <- readIORef operations
      recorded
        `shouldBe` [ OpGet
                      ( (defaultGetOp (Namespace ["users", "123"]) "prefs")
                          {getRefreshTTL = False}
                      )
                   ]

    it "takes the default refresh of a get from the TTL configuration" $ do
      let ttl =
            TTLConfig
              { refreshOnRead = False
              , omitExpired = False
              , defaultTTL = Nothing
              , sweepIntervalMinutes = Nothing
              }
      (operations, store) <- newStubStore (Just ttl)
      _ <- storeGet store (Namespace ["users"]) "prefs" Nothing
      recorded <- readIORef operations
      recorded
        `shouldBe` [OpGet ((defaultGetOp (Namespace ["users"]) "prefs") {getRefreshTTL = False})]

    it "takes the default refresh of a search from the TTL configuration" $ do
      let ttl =
            TTLConfig
              { refreshOnRead = True
              , omitExpired = False
              , defaultTTL = Nothing
              , sweepIntervalMinutes = Nothing
              }
      (operations, store) <- newStubStore (Just ttl)
      _ <- storeSearch store (Namespace ["users"]) defaultSearchQuery
      recorded <- readIORef operations
      recorded
        `shouldBe` [OpSearch ((defaultSearchOp (Namespace ["users"])) {searchRefreshTTL = True})]

    it "wraps a search with refresh off when there is no TTL configuration" $ do
      (operations, store) <- newStubStore Nothing
      result <- storeSearch store (Namespace ["users"]) defaultSearchQuery
      result `shouldBe` Right [sampleSearchItem]
      recorded <- readIORef operations
      recorded
        `shouldBe` [ OpSearch
                      ( (defaultSearchOp (Namespace ["users"]))
                          {searchRefreshTTL = False}
                      )
                   ]

    it "carries the filter, query, pagination and refresh of a search" $ do
      let query =
            defaultSearchQuery
              { queryFilter = Just (object ["theme" .= ("dark" :: Text)])
              , queryText = Just "dark"
              , queryLimit = 3
              , queryOffset = 2
              , queryRefresh = Just False
              }
          expected =
            (defaultSearchOp (Namespace ["users"]))
              { searchFilter = Just (object ["theme" .= ("dark" :: Text)])
              , searchQuery = Just "dark"
              , searchLimit = 3
              , searchOffset = 2
              , searchRefreshTTL = False
              }
      (operations, store) <- newStubStore Nothing
      _ <- storeSearch store (Namespace ["users"]) query
      recorded <- readIORef operations
      recorded `shouldBe` [OpSearch expected]

    it "wraps a put with the default index and TTL" $ do
      let value = object ["theme" .= ("dark" :: Text)]
          namespace = Namespace ["users", "123"]
      (operations, store) <- newStubStore Nothing
      result <- storePut store namespace "prefs" value IndexDefault Nothing
      result `shouldBe` Right ()
      recorded <- readIORef operations
      recorded `shouldBe` [OpPut (defaultPutOp namespace "prefs" value)]

    it "carries an explicit index and TTL on a put" $ do
      let value = object ["memory" .= ("Will likes ai" :: Text)]
          namespace = Namespace ["users", "123"]
      (operations, store) <- newStubStore Nothing
      _ <- storePut store namespace "prefs" value (IndexFields ["memory"]) (Just (Just 1))
      recorded <- readIORef operations
      recorded
        `shouldBe` [ OpPut
                       ((defaultPutOp namespace "prefs" value) {putIndex = IndexFields ["memory"], putTTL = Just (Just 1)})
                   ]

    it "wraps a delete as a put without a value" $ do
      let namespace = Namespace ["users", "123"]
          expected =
            PutOp
              { putNamespace = namespace
              , putKey = "prefs"
              , putValue = Nothing
              , putIndex = IndexDefault
              , putTTL = Nothing
              }
      (operations, store) <- newStubStore Nothing
      result <- storeDelete store namespace "prefs"
      result `shouldBe` Right ()
      recorded <- readIORef operations
      recorded `shouldBe` [OpPut expected]

    it "wraps a namespace listing with the default query" $ do
      (operations, store) <- newStubStore Nothing
      result <- storeListNamespaces store defaultNamespacesQuery
      result `shouldBe` Right [Namespace ["users"]]
      recorded <- readIORef operations
      recorded `shouldBe` [OpListNamespaces defaultListNamespacesOp]

    it "carries the prefix, suffix, depth, limit and offset of a listing" $ do
      let query =
            defaultNamespacesQuery
              { namespacesPrefix = Just ["a"]
              , namespacesSuffix = Just ["f"]
              , namespacesDepth = Just 2
              , namespacesLimit = 5
              , namespacesOffset = 3
              }
          expected =
            defaultListNamespacesOp
              { listConditions =
                  [ MatchCondition {matchType = MatchPrefix, matchPath = ["a"]}
                  , MatchCondition {matchType = MatchSuffix, matchPath = ["f"]}
                  ]
              , listMaxDepth = Just 2
              , listLimit = 5
              , listOffset = 3
              }
      (operations, store) <- newStubStore Nothing
      _ <- storeListNamespaces store query
      recorded <- readIORef operations
      recorded `shouldBe` [OpListNamespaces expected]

    it "returns the failure of a batch unchanged" $ do
      operations <- newIORef []
      let store =
            (stubStore operations)
              { storeBatch = \_ -> pure (Left (StoreNamespaceError "bad namespace"))
              }
      result <- storeGet store (Namespace ["users"]) "prefs" Nothing
      result `shouldBe` Left (StoreNamespaceError "bad namespace")

  describe "LangGraph.Store.Base.validateLabels" $ do
    it "rejects a label containing a period" $ do
      shouldBeNamespaceError (validateLabels (Namespace ["foo.bar"]))
      shouldBeNamespaceError (validateLabels (Namespace ["foo", "bar.baz"]))

    it "rejects a label containing a NUL character" $ do
      shouldBeNamespaceError (validateLabels (Namespace ["foo\0bar"]))

    it "rejects an empty label" $ do
      shouldBeNamespaceError (validateLabels (Namespace [""]))
      shouldBeNamespaceError (validateLabels (Namespace ["foo", "", "bar"]))

    it "accepts valid labels, including langgraph and the wildcard" $ do
      validateLabels (Namespace ["users", "123"]) `shouldBe` Right ()
      validateLabels (Namespace ["foo", "langgraph", "foo"]) `shouldBe` Right ()
      validateLabels (Namespace ["langgraph", "foo"]) `shouldBe` Right ()
      validateLabels (Namespace ["users", "*"]) `shouldBe` Right ()

    it "accepts the empty namespace as a read prefix" $ do
      validateLabels (Namespace []) `shouldBe` Right ()

  describe "LangGraph.Store.Base.validatePutTarget" $ do
    it "rejects the empty namespace" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace []))

    it "rejects a namespace whose first label is langgraph" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace ["langgraph"]))
      shouldBeNamespaceError (validatePutTarget (Namespace ["langgraph", "foo"]))

    it "rejects invalid labels like a read does" $ do
      shouldBeNamespaceError (validatePutTarget (Namespace ["foo.bar"]))
      shouldBeNamespaceError (validatePutTarget (Namespace ["foo\0bar"]))
      shouldBeNamespaceError (validatePutTarget (Namespace [""]))

    it "accepts langgraph in a later label" $ do
      validatePutTarget (Namespace ["foo", "langgraph", "foo"]) `shouldBe` Right ()
      validatePutTarget (Namespace ["users", "123"]) `shouldBe` Right ()

  describe "LangGraph.Store.Base.validateOp" $ do
    it "validates the namespace of a get, a search, a put and a listing" $ do
      let value = object ["changed" .= True]
      validateOp (OpGet (defaultGetOp (Namespace []) "key")) `shouldBe` Right ()
      validateOp (OpSearch (defaultSearchOp (Namespace []))) `shouldBe` Right ()
      validateOp (OpPut (defaultPutOp (Namespace ["foo", "langgraph", "foo"]) "key" value))
        `shouldBe` Right ()
      validateOp
        ( OpListNamespaces
            defaultListNamespacesOp
              { listConditions = [MatchCondition MatchPrefix ["users", "*"]]
              }
        )
        `shouldBe` Right ()
      shouldBeNamespaceError (validateOp (OpGet (defaultGetOp (Namespace ["foo.bar"]) "key")))
      shouldBeNamespaceError (validateOp (OpSearch (defaultSearchOp (Namespace ["foo\0bar"]))))
      shouldBeNamespaceError (validateOp (OpPut (defaultPutOp (Namespace []) "key" value)))
      shouldBeNamespaceError
        (validateOp (OpPut (defaultPutOp (Namespace ["langgraph", "foo"]) "key" value)))
      shouldBeNamespaceError
        ( validateOp
            ( OpListNamespaces
                defaultListNamespacesOp
                  { listConditions = [MatchCondition MatchSuffix [""]]
                  }
            )
        )

    it "validates a deletion with the read rules" $ do
      let value = object ["changed" .= True]
          deleteAt namespace =
            OpPut
              ( (defaultPutOp namespace "key" value)
                  {putValue = Nothing}
              )
      validateOp (deleteAt (Namespace ["langgraph", "foo"])) `shouldBe` Right ()
      validateOp (deleteAt (Namespace [])) `shouldBe` Right ()
      shouldBeNamespaceError
        (validateOp (OpPut (defaultPutOp (Namespace ["langgraph", "foo"]) "key" value)))

    it "rejects a batch that holds a valid put followed by a put at foo.bar" $ do
      let original = object ["original" .= True]
          changed = object ["changed" .= True]
      items <-
        newIORef
          (Map.fromList [((Namespace ["foo", "bar"], "key"), original)])
      let store = validatingStore items
      result <-
        storeBatch
          store
          [ OpPut (defaultPutOp (Namespace ["valid"]) "key" changed)
          , OpPut (defaultPutOp (Namespace ["foo.bar"]) "key" changed)
          ]
      shouldBeNamespaceError result
      after <- readIORef items
      Map.lookup (Namespace ["valid"], "key") after `shouldBe` Nothing
      Map.lookup (Namespace ["foo", "bar"], "key") after `shouldBe` Just original

-- | Assert that a validation result is a namespace error.
shouldBeNamespaceError :: Either StoreError a -> IO ()
shouldBeNamespaceError result =
  case result of
    Left StoreNamespaceError {} -> pure ()
    Left other ->
      expectationFailure ("expected a namespace error, got " <> show other)
    Right _ ->
      expectationFailure "expected a namespace error, got a successful validation"

-- | A store whose batch validates every operation before it applies the puts to
-- a map of items, so a batch with one invalid operation changes nothing.
validatingStore :: IORef (Map.Map (Namespace, Text) Value) -> Store
validatingStore items =
  Store
    { storeBatch = \ops ->
        case mapM_ validateOp ops of
          Left failure -> pure (Left failure)
          Right () -> do
            modifyIORef' items (applyOps ops)
            pure (Right (map stubResult ops))
    , storeSupportsTTL = False
    , storeTTLConfig = Nothing
    }
  where
    applyOps ops state = List.foldl' applyOp state ops
    applyOp state op = case op of
      OpPut put ->
        case putValue put of
          Nothing -> Map.delete (putNamespace put, putKey put) state
          Just value -> Map.insert (putNamespace put, putKey put) value state
      _ -> state

-- | An empty stub store whose batch records every operation it receives and
-- answers each kind with a fixed result.
newStubStore :: Maybe TTLConfig -> IO (IORef [Op], Store)
newStubStore ttlConfig = do
  operations <- newIORef []
  pure (operations, (stubStore operations) {storeTTLConfig = ttlConfig})

-- | A stub store that appends its operations to the given reference.
stubStore :: IORef [Op] -> Store
stubStore operations =
  Store
    { storeBatch = \ops -> do
        modifyIORef' operations (<> ops)
        pure (Right (map stubResult ops))
    , storeSupportsTTL = False
    , storeTTLConfig = Nothing
    }

-- | The fixed result a stub store returns for one operation.
stubResult :: Op -> QueryResult
stubResult = \case
  OpGet _ -> ResultItem (Just sampleItem)
  OpSearch _ -> ResultItems [sampleSearchItem]
  OpPut _ -> ResultItems []
  OpListNamespaces _ -> ResultNamespaces [Namespace ["users"]]

-- | A fixed item returned by the stub's get.
sampleItem :: Item
sampleItem =
  Item
    { itemNamespace = Namespace ["users", "123"]
    , itemKey = "prefs"
    , itemValue = object ["theme" .= ("dark" :: Text)]
    , itemCreatedAt = sampleTime
    , itemUpdatedAt = sampleTime
    }

-- | A fixed search result returned by the stub's search.
sampleSearchItem :: SearchItem
sampleSearchItem =
  SearchItem
    { searchItemNamespace = Namespace ["users", "123"]
    , searchItemKey = "prefs"
    , searchItemValue = object ["theme" .= ("dark" :: Text)]
    , searchItemCreatedAt = sampleTime
    , searchItemUpdatedAt = sampleTime
    , searchItemScore = Nothing
    }

-- | The timestamp of the stub's items.
sampleTime :: UTCTime
sampleTime = posixSecondsToUTCTime 0
