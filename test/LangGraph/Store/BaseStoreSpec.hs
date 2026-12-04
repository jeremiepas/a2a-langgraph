module LangGraph.Store.BaseStoreSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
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
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchOp (..)
  , StoreError (..)
  , TTLConfig (..)
  , defaultGetOp
  , defaultListNamespacesOp
  , defaultPutOp
  , defaultSearchOp
  , validateLabels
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

-- | Assert that a validation result is a namespace error.
shouldBeNamespaceError :: Either StoreError a -> IO ()
shouldBeNamespaceError result =
  case result of
    Left StoreNamespaceError {} -> pure ()
    Left other ->
      expectationFailure ("expected a namespace error, got " <> show other)
    Right _ ->
      expectationFailure "expected a namespace error, got a successful validation"
