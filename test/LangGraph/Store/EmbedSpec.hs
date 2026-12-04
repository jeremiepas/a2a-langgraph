module LangGraph.Store.EmbedSpec (spec) where

import LangGraph.Store.Base (StoreError (..))
import LangGraph.Store.Base.Embed (PathToken (..), tokenizePath)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The tests of index path tokenizing.
spec :: Spec
spec = do
  describe "LangGraph.Store.Base.Embed.tokenizePath" $ do
    it "splits periods into fields" $ do
      tokenizePath "info.age" `shouldBe` Right [PathField "info", PathField "age"]
      tokenizePath "info.metadata.name"
        `shouldBe` Right [PathField "info", PathField "metadata", PathField "name"]

    it "splits a non-negative and a negative array index" $ do
      tokenizePath "items[0].value"
        `shouldBe` Right [PathField "items", PathIndex 0, PathField "value"]
      tokenizePath "items[-1].value"
        `shouldBe` Right [PathField "items", PathIndex (-1), PathField "value"]

    it "splits the array wildcard and the field wildcard" $ do
      tokenizePath "items[*].value"
        `shouldBe` Right [PathField "items", PathArrayWildcard, PathField "value"]
      tokenizePath "info.metadata.*"
        `shouldBe` Right [PathField "info", PathField "metadata", PathWildcard]

    it "splits a multi-field selection after an array wildcard" $ do
      tokenizePath "items[*].{id,value}"
        `shouldBe` Right
          [ PathField "items"
          , PathArrayWildcard
          , PathFields ["id", "value"]
          ]

    it "keeps periods inside a multi-field selection as separate field paths" $ do
      tokenizePath "{name,info.age}"
        `shouldBe` Right [PathFields ["name", "info.age"]]

    it "gives no token for the whole-value root paths" $ do
      tokenizePath "" `shouldBe` Right []
      tokenizePath "$" `shouldBe` Right []

    it "rejects the malformed paths items[], items[abc] and {unclosed" $ do
      shouldBePathError (tokenizePath "items[]")
      shouldBePathError (tokenizePath "items[abc]")
      shouldBePathError (tokenizePath "{unclosed")

    it "rejects a missing closing bracket and a missing closing brace" $ do
      shouldBePathError (tokenizePath "items[0")
      shouldBePathError (tokenizePath "{name")

-- | Assert that tokenizing a path failed with an embedding error.
shouldBePathError :: Either StoreError [PathToken] -> IO ()
shouldBePathError result =
  case result of
    Left StoreEmbeddingError {} -> pure ()
    Left other ->
      expectationFailure ("expected an embedding error, got " <> show other)
    Right tokens ->
      expectationFailure ("expected a path error, got " <> show tokens)
