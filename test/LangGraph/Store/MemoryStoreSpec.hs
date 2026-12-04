module LangGraph.Store.MemoryStoreSpec (spec) where

import Control.Concurrent.STM (readTVarIO)
import Data.Aeson (object, (.=))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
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

  it "Pagination reproduces the full listing: returns search pages that concatenate to the full listing" $ do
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

  it "Filter and pagination compose: composes a filter with the limit and the offset" $ do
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

  it "The default limit is 10 and an empty prefix matches everything: uses the default limit and lets an empty prefix match every namespace" $ do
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

  it "Prefix, suffix and both: lists namespaces by prefix, suffix and both" $ do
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

  it "Wildcard matches one label: matches exactly one label with the wildcard" $ do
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

  it "Maximum depth truncates and removes duplicates: truncates every result and removes the duplicates" $ do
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

  it "Limit and offset follow the sorted order: follows the sorted order with the limit and the offset" $ do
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

  it "Empty store: lists no namespace on a store that holds no item" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
    namespaces <-
      expectRight =<< storeListNamespaces interface defaultNamespacesQuery
    namespaces `shouldBe` []

  it "A new store is empty" $ do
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

  it "A store without TTL support refuses it" $ do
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

  it "A store without TTL support accepts an explicit no-expiry TTL" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespace = Namespace ["users", "123"]
        value = object ["theme" .= ("dark" :: Text)]
    expectRight
      =<< storePut interface namespace "prefs" value IndexDefault (Just Nothing)
    found <- expectRight =<< storeGet interface namespace "prefs" Nothing
    found `shouldSatisfy` isJust

  it "The closest item ranks first: ranks the closest item first with a score" $ do
    store <-
      newMemoryStore
        (Just (textIndex (bagOfWords ["apple", "pie", "zzz", "qqq"])))
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        put :: Text -> Text -> IO ()
        put key text =
          expectRight
            =<< storePut
              interface
              namespace
              key
              (object ["text" .= text])
              IndexDefault
              Nothing
    mapM_
      (\index -> put ("doc" <> Text.pack (show index)) ("zzz qqq " <> Text.pack (show index)))
      [0 .. 3 :: Int]
    put "apple" "apple pie"
    results <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "apple pie", queryLimit = 1}
    case results of
      [result] -> do
        searchItemKey result `shouldBe` "apple"
        searchItemValue result `shouldBe` object ["text" .= ("apple pie" :: Text)]
        searchItemScore result `shouldSatisfy` isJust
      _ -> expectationFailure ("expected one ranked result, got " <> show results)

  it "A new value replaces the old vectors: replaces the vectors of an updated value" $ do
    store <-
      newMemoryStore
        ( Just
            ( textIndex
                (bagOfWords ["zany", "zebra", "xerxes", "new", "text", "about", "dogs"])
            )
        )
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        key = "doc"
        search query =
          expectRight
            =<< storeSearch
              interface
              namespace
              defaultSearchQuery {queryText = Just query, queryLimit = 10}
    expectRight
      =<< storePut
        interface
        namespace
        key
        (object ["text" .= ("zany zebra Xerxes" :: Text)])
        IndexDefault
        Nothing
    before <- search "Zany Xerxes"
    let scoreBefore = scoreOf key before
    scoreBefore `shouldSatisfy` isJust
    expectRight
      =<< storePut
        interface
        namespace
        key
        (object ["text" .= ("new text about dogs" :: Text)])
        IndexDefault
        Nothing
    afterOldQuery <- search "Zany Xerxes"
    afterNewQuery <- search "new text about dogs"
    let scoreAfterUpdate = scoreOf key afterOldQuery
        scoreNew = scoreOf key afterNewQuery
    case (scoreBefore, scoreAfterUpdate, scoreNew) of
      (Just beforeScore, Just loweredScore, Just newScore) -> do
        loweredScore `shouldSatisfy` (< beforeScore)
        newScore `shouldSatisfy` (> loweredScore)
      _ ->
        expectationFailure
          ( "expected three scores, got "
              <> show (scoreBefore, scoreAfterUpdate, scoreNew)
          )

  it "An item with the index disabled is not ranked: leaves an item put with the index disabled out of a query" $ do
    store <-
      newMemoryStore
        (Just (textIndex (bagOfWords ["alpha", "beta"])))
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        put :: Text -> Text -> IndexSpec -> IO ()
        put key text index =
          expectRight
            =<< storePut
              interface
              namespace
              key
              (object ["text" .= text])
              index
              Nothing
    mapM_
      (\index -> put ("doc" <> Text.pack (show index)) "alpha beta" IndexDefault)
      [0 .. 4 :: Int]
    put "unindexed" "alpha beta" IndexDisabled
    results <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "alpha beta", queryLimit = 3}
    length results `shouldBe` 3
    map searchItemKey results `shouldSatisfy` notElem "unindexed"
    map searchItemScore results `shouldSatisfy` all isJust

  it "Pagination of a semantic search: paginates a ranked search with the offset and the limit" $ do
    store <-
      newMemoryStore
        (Just (textIndex (bagOfWords ["test", "alpha", "beta", "gamma", "zzz"])))
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        texts :: [Text]
        texts =
          [ "test"
          , "test alpha"
          , "test alpha beta"
          , "test alpha beta gamma"
          , "zzz"
          ]
        put :: (Int, Text) -> IO ()
        put (index, text) =
          expectRight
            =<< storePut
              interface
              namespace
              ("doc" <> Text.pack (show index))
              (object ["text" .= text])
              IndexDefault
              Nothing
    mapM_ put (zip [0 :: Int ..] texts)
    firstPage <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "test", queryLimit = 2}
    secondPage <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery
            { queryText = Just "test"
            , queryLimit = 2
            , queryOffset = 2
            }
    length firstPage `shouldBe` 2
    length secondPage `shouldBe` 2
    Set.disjoint
      (Set.fromList (map searchItemKey firstPage))
      (Set.fromList (map searchItemKey secondPage))
      `shouldBe` True
    scoresNonIncreasing firstPage
    scoresNonIncreasing secondPage
    everyResult <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "test", queryLimit = 10}
    length everyResult `shouldBe` 5

  it "An item without a vector fills the remaining room: returns a scoreless item after the scored ones" $ do
    store <-
      newMemoryStore
        (Just (textIndex (bagOfWords ["apple", "pie"])))
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        put :: Text -> Text -> IndexSpec -> IO ()
        put key text index =
          expectRight
            =<< storePut
              interface
              namespace
              key
              (object ["text" .= text])
              index
              Nothing
    mapM_
      (\index -> put ("indexed" <> Text.pack (show index)) "apple pie" IndexDefault)
      [0 .. 3 :: Int]
    put "unindexed" "apple pie" IndexDisabled
    results <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "apple pie", queryLimit = 5}
    case results of
      [first, second, third, fourth, scoreless] -> do
        map searchItemScore [first, second, third, fourth]
          `shouldBe` [Just 1, Just 1, Just 1, Just 1]
        searchItemKey scoreless `shouldBe` "unindexed"
        searchItemScore scoreless `shouldBe` Nothing
      _ ->
        expectationFailure
          ("expected four scored items and one scoreless item, got " <> show results)

  it "Without an index a query returns items without scores: ignores a query when the store has no index" $ do
    store <- newMemoryStore Nothing
    let interface = memoryStore store
        namespace = Namespace ["users"]
        value = object ["memory" .= ("Will likes ai" :: Text)]
    expectRight
      =<< storePut interface namespace "prefs" value (IndexFields ["memory"]) Nothing
    results <-
      expectRight
        =<< storeSearch
          interface
          namespace
          defaultSearchQuery {queryText = Just "ai"}
    case results of
      [result] -> do
        searchItemValue result `shouldBe` value
        searchItemScore result `shouldBe` Nothing
      _ -> expectationFailure ("expected one plain result, got " <> show results)

  it "A vector count mismatch is an error: refuses a put whose embedding count differs" $ do
    store <-
      newMemoryStore
        ( Just
            IndexConfig
              { indexDims = 2
              , indexEmbed = \_ -> pure [[1.0, 0.0]]
              , indexFields = ["*"]
              }
        )
    let interface = memoryStore store
        namespace = Namespace ["docs"]
        value = object ["a" .= ("x" :: Text), "b" .= ("y" :: Text)]
    result <- storePut interface namespace "doc" value IndexDefault Nothing
    shouldBeEmbeddingError result
    found <- expectRight =<< storeGet interface namespace "doc" Nothing
    found `shouldBe` Nothing

  it "A query whose embedding count differs is an error" $ do
    store <-
      newMemoryStore
        ( Just
            IndexConfig
              { indexDims = 2
              , indexEmbed = \_ -> pure []
              , indexFields = ["text"]
              }
        )
    let interface = memoryStore store
        namespace = Namespace ["docs"]
    expectRight
      =<< storePut
        interface
        namespace
        "doc"
        (object ["text" .= ("alpha" :: Text)])
        IndexDisabled
        Nothing
    result <-
      storeSearch
        interface
        namespace
        defaultSearchQuery {queryText = Just "alpha"}
    shouldBeEmbeddingError result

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

-- | Assert that a put failed with the embedding error.
shouldBeEmbeddingError :: Either StoreError a -> IO ()
shouldBeEmbeddingError result =
  case result of
    Left StoreEmbeddingError {} -> pure ()
    Left other ->
      expectationFailure ("expected an embedding error, got " <> show other)
    Right _ ->
      expectationFailure "expected an embedding error, got a successful put"

-- | An index configuration that indexes one @text@ field.
textIndex :: ([Text] -> IO [[Double]]) -> IndexConfig
textIndex embed =
  IndexConfig
    { indexDims = 2
    , indexEmbed = embed
    , indexFields = ["text"]
    }

-- | A deterministic embedding over a fixed vocabulary: the vector counts, for
-- each vocabulary word, how many times the lower-cased text contains it.
bagOfWords :: [Text] -> [Text] -> IO [[Double]]
bagOfWords vocabulary texts =
  pure (map (vector . Text.words . Text.toLower) texts)
  where
    vector wordsInText =
      [ fromIntegral (length (filter (== word) wordsInText))
      | word <- vocabulary
      ]

-- | The score a search gave to the result at the given key, or 'Nothing'.
scoreOf :: Text -> [SearchItem] -> Maybe Double
scoreOf key results =
  case filter ((== key) . searchItemKey) results of
    result : _ -> searchItemScore result
    [] -> Nothing

-- | Assert that every result carries a score and that the scores never rise.
scoresNonIncreasing :: [SearchItem] -> IO ()
scoresNonIncreasing results =
  case traverse searchItemScore results of
    Just scores ->
      and (zipWith (>=) scores (drop 1 scores)) `shouldBe` True
    Nothing ->
      expectationFailure "expected every ranked result to carry a score"
