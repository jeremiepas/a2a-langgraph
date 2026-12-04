module LangGraph.Store.MemoryStoreSpec (spec) where

import Control.Concurrent.STM (readTVarIO)
import Data.Aeson (object, (.=))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import LangGraph.Store.Base
  ( IndexSpec (..)
  , Item (..)
  , Namespace (..)
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchQuery (..)
  , Store (..)
  , StoreError (..)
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
import LangGraph.Store.Memory (MemoryStore (..), newMemoryStore)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The tests of the in-memory store's get, put and delete operations.
spec :: Spec
spec = describe "LangGraph.Store.Memory" $ do
  it "puts, reads, replaces and deletes one item" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespace = Namespace ["test", "documents"]
        firstValue = object ["title" .= ("First" :: Text)]
        updatedValue = object ["title" .= ("Updated" :: Text)]
    expectRight
      =<< storePut interface namespace "doc1" firstValue IndexDefault Nothing
    written <- expectItem =<< storeGet interface namespace "doc1" Nothing
    itemNamespace written `shouldBe` namespace
    itemKey written `shouldBe` "doc1"
    itemValue written `shouldBe` firstValue
    itemCreatedAt written `shouldSatisfy` (> posixSecondsToUTCTime 0)
    itemUpdatedAt written `shouldSatisfy` (> posixSecondsToUTCTime 0)

    expectRight
      =<< storePut interface namespace "doc1" updatedValue IndexDefault Nothing
    replaced <- expectItem =<< storeGet interface namespace "doc1" Nothing
    itemValue replaced `shouldBe` updatedValue
    itemCreatedAt replaced `shouldBe` itemCreatedAt written
    items <- readTVarIO (memoryItems store)
    Map.size items `shouldBe` 1

    expectRight =<< storeDelete interface namespace "doc1"
    removed <- expectRight =<< storeGet interface namespace "doc1" Nothing
    removed `shouldBe` Nothing
    afterDelete <- readTVarIO (memoryItems store)
    Map.null afterDelete `shouldBe` True

  it "returns a search result without a score when there is no query" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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
      _ -> expectationFailure ("expected one search result, got " <> show results)

  it "paginationReproducesFullListing: returns search pages that concatenate to the full listing" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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
    Set.fromList (map searchItemNamespace full) `shouldBe` Set.fromList matches
    map searchItemNamespace full `shouldBe` concatMap (replicate 7) matches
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

  it "filterAndPaginationCompose: composes a filter with the limit and the offset" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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

  it "defaultSearchLimitAndEmptyPrefix: uses the default limit and lets an empty prefix match every namespace" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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

    otherStore <- newMemoryStore Nothing
    let otherInterface = memoryStore otherStore
    expectRight
      =<< storePut otherInterface (Namespace ["a"]) "one" (object ["n" .= (1 :: Int)]) IndexDefault Nothing
    expectRight
      =<< storePut otherInterface (Namespace ["b", "c"]) "two" (object ["n" .= (2 :: Int)]) IndexDefault Nothing
    everywhere <-
      expectRight =<< storeSearch otherInterface (Namespace []) defaultSearchQuery
    length everywhere `shouldBe` 2

  it "keeps a key invisible in another namespace" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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

  it "returns one result per get, put and delete operation in order" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        firstNamespace = Namespace ["test", "foo"]
        secondNamespace = Namespace ["test", "bar"]
        firstValue = object ["data" .= ("value1" :: Text)]
        secondValue = object ["data" .= ("value2" :: Text)]
        secondPut = defaultPutOp secondNamespace "key2" secondValue
    expectRight
      =<< storePut interface firstNamespace "key1" firstValue IndexDefault Nothing
    results <-
      expectRight
        =<< storeBatch
          interface
          [ OpGet (defaultGetOp firstNamespace "key1")
          , OpPut secondPut
          , OpGet (defaultGetOp firstNamespace "key1")
          , OpPut secondPut {putValue = Nothing}
          , OpGet (defaultGetOp secondNamespace "key2")
          ]
    case results of
      [ ResultItem (Just first)
        , ResultItems []
        , ResultItem (Just second)
        , ResultItems []
        , ResultItem Nothing
        ] -> do
          itemKey first `shouldBe` "key1"
          itemValue first `shouldBe` firstValue
          itemKey second `shouldBe` "key1"
          itemValue second `shouldBe` firstValue
      _ -> expectationFailure ("unexpected batch results: " <> show results)

  it "prefixSuffixAndBoth: lists namespaces by prefix, suffix and both" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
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
        put namespace =
          expectRight
            =<< storePut
              interface
              namespace
              "item"
              (object ["key" .= ("prefix suffix" :: Text)])
              IndexDefault
              Nothing
    mapM_ put namespaces
    listedPrefixAB <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesPrefix = Just ["a", "b"] })
    listedPrefixAB `shouldBe`
      [ Namespace ["a", "b", "c"]
      , Namespace ["a", "b", "d", "e"]
      , Namespace ["a", "b", "d", "i"]
      , Namespace ["a", "b", "f"]
      ]
    listedSuffixF <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery {namespacesSuffix = Just ["f"]})
    listedSuffixF `shouldBe`
      [ Namespace ["a", "b", "f"]
      , Namespace ["a", "c", "f"]
      , Namespace ["b", "a", "f"]
      ]
    listedBoth <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesPrefix = Just ["a"]
            , namespacesSuffix = Just ["f"] })
    listedBoth `shouldBe`
      [ Namespace ["a", "b", "f"]
      , Namespace ["a", "c", "f"]
      ]

  it "wildcardMatchesOneLabel: matches exactly one label with the wildcard" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespaces =
          [ Namespace ["users", "123"]
          , Namespace ["users", "456"]
          , Namespace ["users", "789", "settings"]
          , Namespace ["admin", "users", "789"]
          , Namespace ["guests", "123"]
          , Namespace ["guests", "456", "preferences"]
          ]
        put namespace =
          expectRight
            =<< storePut
              interface
              namespace
              "item"
              (object ["key" .= ("wild" :: Text)])
              IndexDefault
              Nothing
    mapM_ put namespaces
    prefixUsersStar <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesPrefix = Just ["users", "*"] })
    prefixUsersStar `shouldBe`
      [ Namespace ["users", "123"]
      , Namespace ["users", "456"]
      , Namespace ["users", "789", "settings"]
      ]
    suffixStarPreferences <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesSuffix = Just ["*", "preferences"] })
    suffixStarPreferences `shouldBe`
      [ Namespace ["guests", "456", "preferences"] ]

  it "maxDepthTruncatesAndDedupes: truncates every result and removes the duplicates" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespaces =
          [ Namespace ["a", "b", "c", "d"]
          , Namespace ["a", "b", "c", "e"]
          , Namespace ["a", "b", "f"]
          , Namespace ["a", "g"]
          , Namespace ["h", "i", "j", "k"]
          ]
        put namespace =
          expectRight
            =<< storePut
              interface
              namespace
              "item"
              (object ["key" .= ("maxdepth" :: Text)])
              IndexDefault
              Nothing
    mapM_ put namespaces
    truncated <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery {namespacesDepth = Just 2})
    truncated `shouldBe`
      [ Namespace ["a", "b"]
      , Namespace ["a", "g"]
      , Namespace ["h", "i"]
      ]

  it "listingPagination: follows the sorted order with the limit and the offset" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespaces =
          [ Namespace ["a", "b", "c"]
          , Namespace ["a", "b", "d", "e"]
          , Namespace ["a", "b", "d", "i"]
          , Namespace ["a", "b", "f"]
          ]
        put namespace =
          expectRight
            =<< storePut
              interface
              namespace
              "item"
              (object ["key" .= ("pagination" :: Text)])
              IndexDefault
              Nothing
    mapM_ put namespaces
    limited <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesPrefix = Just ["a", "b"]
            , namespacesLimit = 2 })
    limited `shouldBe`
      [ Namespace ["a", "b", "c"]
      , Namespace ["a", "b", "d", "e"]
      ]
    offset <-
      expectRight
        =<< storeListNamespaces
          interface
          (defaultNamespacesQuery
            { namespacesPrefix = Just ["a", "b"]
            , namespacesOffset = 2 })
    offset `shouldBe`
      [ Namespace ["a", "b", "d", "i"]
      , Namespace ["a", "b", "f"]
      ]

  it "emptyStoreListsNothing: lists no namespace on a store that holds no item" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
    namespaces <-
      expectRight =<< storeListNamespaces interface defaultNamespacesQuery
    namespaces `shouldBe` []

  it "starts empty and keeps separate stores apart" $ do
    firstStore <- newMemoryStore Nothing
    secondStore <- newMemoryStore Nothing
    let firstInterface = memoryStore firstStore
        secondInterface = memoryStore secondStore
        value = object ["name" .= ("Ada" :: Text)]
    expectRight
      =<< storePut firstInterface (Namespace ["users", "123"]) "profile" value IndexDefault Nothing
    expectRight
      =<< storePut firstInterface (Namespace ["users", "456"]) "profile" value IndexDefault Nothing
    namespaces <-
      expectRight =<< storeListNamespaces firstInterface defaultNamespacesQuery
    namespaces
      `shouldBe` [Namespace ["users", "123"], Namespace ["users", "456"]]
    otherNamespaces <-
      expectRight =<< storeListNamespaces secondInterface defaultNamespacesQuery
    otherNamespaces `shouldBe` []

  it "refuses an explicit TTL and leaves the item unstored" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespace = Namespace ["users", "123"]
        value = object ["theme" .= ("dark" :: Text)]
    storeSupportsTTL interface `shouldBe` False
    storeTTLConfig interface `shouldBe` Nothing
    result <-
      storePut interface namespace "prefs" value IndexDefault (Just (Just 1))
    shouldBeTTLError result
    found <- expectRight =<< storeGet interface namespace "prefs" Nothing
    found `shouldBe` Nothing
    items <- readTVarIO (memoryItems store)
    Map.null items `shouldBe` True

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

-- | Assert that a put failed with the time-to-live error.
shouldBeTTLError :: Either StoreError a -> IO ()
shouldBeTTLError result =
  case result of
    Left StoreTTLError {} -> pure ()
    Left other ->
      expectationFailure ("expected a TTL error, got " <> show other)
    Right _ ->
      expectationFailure "expected a TTL error, got a successful put"
