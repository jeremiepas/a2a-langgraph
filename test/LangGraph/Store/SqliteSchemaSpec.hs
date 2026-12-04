module LangGraph.Store.SqliteSchemaSpec (spec) where

import Data.Aeson (Value (..))
import Database.SQLite.Simple (SQLData (..))
import LangGraph.Store.Base (MatchType (..), StoreError (..))
import LangGraph.Store.Filter (FilterOperator (..))
import LangGraph.Store.Sqlite.Schema
  ( escapeGlobLiteral
  , filterToSql
  , namespaceMatchPattern
  , namespacePrefixCondition
  , validFilterKey
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The tests of the SQL form of a filter and the namespace predicates.
spec :: Spec
spec = do
  describe "LangGraph.Store.Sqlite.Schema.escapeGlobLiteral" $ do
    it "escapes a star and opens a bracket as a character class" $ do
      escapeGlobLiteral "a*b" `shouldBe` "a[*]b"
      escapeGlobLiteral "a[b" `shouldBe` "a[[]b"

    it "escapes a question mark and leaves an underscore and a percent alone" $ do
      escapeGlobLiteral "a?b" `shouldBe` "a[?]b"
      escapeGlobLiteral "user_1" `shouldBe` "user_1"
      escapeGlobLiteral "100%" `shouldBe` "100%"

  describe "LangGraph.Store.Sqlite.Schema.namespacePrefixCondition" $ do
    it "scopes a non-empty prefix to the namespace and its descendants" $ do
      namespacePrefixCondition ["foo"]
        `shouldBe` ( "(prefix = ? OR prefix GLOB ?)"
                   , [SQLText "foo", SQLText "foo.*"]
                   )

    it "escapes the GLOB metacharacters of the prefix literal" $ do
      namespacePrefixCondition ["a*b"]
        `shouldBe` ( "(prefix = ? OR prefix GLOB ?)"
                   , [SQLText "a*b", SQLText "a[*]b.*"]
                   )

    it "leaves an empty prefix unconstrained" $ do
      namespacePrefixCondition [] `shouldBe` ("TRUE", [])

  describe "LangGraph.Store.Sqlite.Schema.namespaceMatchPattern" $ do
    it "anchors a prefix pattern on whole labels with a one-label wildcard" $ do
      namespaceMatchPattern ["uid", "*", "alice"] MatchPrefix
        `shouldBe` ("^uid\\.[^.]+\\." <> "alice(\\.|\\Z)")

    it "anchors a suffix pattern on whole trailing labels" $ do
      namespaceMatchPattern ["alice"] MatchSuffix
        `shouldBe` "(^|\\.)alice\\Z"

    it "matches a plain prefix from the start and escapes its labels" $ do
      namespaceMatchPattern ["foo"] MatchPrefix
        `shouldBe` "^foo(\\.|\\Z)"
      namespaceMatchPattern ["user_1"] MatchPrefix
        `shouldBe` "^user_1(\\.|\\Z)"
      namespaceMatchPattern ["a*b"] MatchPrefix
        `shouldBe` "^a\\*b(\\.|\\Z)"

  describe "LangGraph.Store.Sqlite.Schema.filterToSql" $ do
    it "emits the fragment and text parameter of an exact string" $ do
      filterToSql "author" OpEq (String "Alice")
        `shouldBe` Right
          ("json_extract(value, '$.author') = ?", [SQLText "Alice"])

    it "emits the fragment and real parameter of a number" $ do
      filterToSql "score" OpEq (Number 4.5)
        `shouldBe` Right
          ("json_extract(value, '$.score') = ?", [SQLFloat 4.5])

    it "writes a boolean into the fragment without a parameter" $ do
      filterToSql "active" OpEq (Bool True)
        `shouldBe` Right
          ("json_extract(value, '$.active') = 1", [])
      filterToSql "active" OpEq (Bool False)
        `shouldBe` Right
          ("json_extract(value, '$.active') = 0", [])

    it "writes a null into the fragment without a parameter" $ do
      filterToSql "deleted" OpEq Null
        `shouldBe` Right
          ("json_extract(value, '$.deleted') IS NULL", [])

    it "emits the fragment and text parameter of $ne" $ do
      filterToSql "author" OpNe (String "Alice")
        `shouldBe` Right
          ("json_extract(value, '$.author') != ?", [SQLText "Alice"])

    it "casts a numeric comparison to a real and binds its parameter" $ do
      filterToSql "score" OpGte (Number 4.0)
        `shouldBe` Right
          ("CAST(json_extract(value, '$.score') AS REAL) >= ?", [SQLFloat 4.0])

    it "refuses the key a b with a filter error" $ do
      shouldBeFilterError (filterToSql "a b" OpEq (Number 1))

  describe "LangGraph.Store.Sqlite.Schema.validFilterKey" $ do
    it "accepts letters, digits, underscores, dots and hyphens" $ do
      validFilterKey "score_1.0-a" `shouldBe` True
      validFilterKey "author" `shouldBe` True

    it "refuses an empty key and a key with a space" $ do
      validFilterKey "" `shouldBe` False
      validFilterKey "a b" `shouldBe` False

-- | Assert that a filter translation failed with a filter error.
shouldBeFilterError :: Either StoreError a -> IO ()
shouldBeFilterError result =
  case result of
    Left StoreFilterError {} -> pure ()
    Left other ->
      expectationFailure ("expected a filter error, got " <> show other)
    Right _ ->
      expectationFailure "expected a filter error, got a successful translation"
