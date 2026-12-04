module LangGraph.Store.EmbedSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import LangGraph.Store.Base (StoreError (..))
import LangGraph.Store.Base.Embed
  ( PathToken (..)
  , cosineSimilarity
  , ensureEmbeddings
  , getTextAtPath
  , tokenizePath
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldSatisfy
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

  describe "LangGraph.Store.Base.Embed.getTextAtPath" $ do
    it "extracts a field, an array index, a negative index and an array wildcard" $ do
      getTextAtPath extractionValue "info.age" `shouldBe` ["25"]
      getTextAtPath extractionValue "items[0].value" `shouldBe` ["first"]
      getTextAtPath extractionValue "items[-1].value" `shouldBe` ["third"]
      getTextAtPath extractionValue "items[*].value"
        `shouldBe` ["first", "second", "third"]

    it "extracts several field paths in order" $ do
      let value =
            object
              [ "name" .= ("test" :: Text)
              , "info" .= object ["age" .= (25 :: Int)]
              ]
      getTextAtPath value "{name,info.age}" `shouldBe` ["test", "25"]

    it "gives nothing for null, a missing field and an invalid index" $ do
      let value =
            object
              [ "empty" .= Null
              , "empty_list" .= toJSON ([] :: [Int])
              , "empty_dict" .= object []
              ]
      getTextAtPath value "empty" `shouldBe` []
      getTextAtPath value "nonexistent" `shouldBe` []
      getTextAtPath value "items[abc].value" `shouldBe` []

    it "encodes an empty list and an empty object as compact JSON" $ do
      let value =
            object
              [ "empty_list" .= toJSON ([] :: [Int])
              , "empty_dict" .= object []
              ]
      getTextAtPath value "empty_list" `shouldBe` ["[]"]
      getTextAtPath value "empty_dict" `shouldBe` ["{}"]

    it "gives the whole value as sorted-key JSON at the empty path and at $" $ do
      let value = object ["b" .= (1 :: Int), "a" .= (2 :: Int)]
      getTextAtPath value "" `shouldBe` ["{\"a\":2,\"b\":1}"]
      getTextAtPath value "$" `shouldBe` ["{\"a\":2,\"b\":1}"]

  describe "LangGraph.Store.Base.Embed.ensureEmbeddings" $ do
    it "returns one vector per text when the counts match" $ do
      let embed :: [Text] -> IO [[Double]]
          embed texts = pure (map (const [1, 0]) texts)
      result <- ensureEmbeddings embed ["first", "second"]
      result `shouldBe` Right [[1, 0], [1, 0]]

    it "calls the embedding function once with every text" $ do
      seen <- newIORef ([] :: [Text])
      let embed :: [Text] -> IO [[Double]]
          embed texts = do
            writeIORef seen texts
            pure (map (const [1]) texts)
      _ <- ensureEmbeddings embed ["first", "second"]
      texts <- readIORef seen
      texts `shouldBe` ["first", "second"]

    it "rejects 2 texts with 1 returned vector as an embedding error" $ do
      let embed :: [Text] -> IO [[Double]]
          embed _ = pure [[1, 0]]
      result <- ensureEmbeddings embed ["first", "second"]
      shouldBeEmbeddingError result

    it "accepts an empty text list with an empty vector list" $ do
      result <- ensureEmbeddings (\_ -> pure ([] :: [[Double]])) []
      result `shouldBe` Right []

  describe "LangGraph.Store.Base.Embed.cosineSimilarity" $ do
    it "scores a vector compared with itself as 1" $ do
      cosineSimilarity [1, 2, 3] [1, 2, 3] `shouldBe` 1
      cosineSimilarity [0.5, -0.25, 1.5] [0.5, -0.25, 1.5] `shouldBe` 1

    it "scores an orthogonal vector as 0" $ do
      cosineSimilarity [1, 0] [0, 1] `shouldBe` 0
      cosineSimilarity [1, 2, 3] [-2, 1, 0] `shouldBe` 0

    it "scores a zero vector as 0" $ do
      cosineSimilarity [0, 0] [1, 2] `shouldBe` 0
      cosineSimilarity [1, 2] [0, 0] `shouldBe` 0
      cosineSimilarity [0, 0] [0, 0] `shouldBe` 0

    it "scores opposite vectors near -1" $ do
      let score = cosineSimilarity [1, 2] [-1, -2]
      score `shouldSatisfy` inUnitInterval
      score `shouldSatisfy` (< -0.99)

    it "keeps every score within -1 and 1" $ do
      cosineSimilarity [1, 2, 3] [4, 5, 6] `shouldSatisfy` inUnitInterval
      cosineSimilarity [1, 2] [3, 4] `shouldSatisfy` inUnitInterval

-- | Whether a cosine similarity lies in the closed interval @[-1, 1]@.
inUnitInterval :: Double -> Bool
inUnitInterval score = score >= -1 && score <= 1

-- | Assert that an embedding call failed with an embedding error.
shouldBeEmbeddingError :: Either StoreError a -> IO ()
shouldBeEmbeddingError result =
  case result of
    Left StoreEmbeddingError {} -> pure ()
    Left other ->
      expectationFailure ("expected an embedding error, got " <> show other)
    Right _ ->
      expectationFailure "expected an embedding error, got a successful embedding"

-- | The value the text extraction cases read fields, indexes and arrays from.
extractionValue :: Value
extractionValue =
  object
    [ "name" .= ("test" :: Text)
    , "info" .= object ["age" .= (25 :: Int)]
    , "items"
        .= [ object ["value" .= ("first" :: Text)]
           , object ["value" .= ("second" :: Text)]
           , object ["value" .= ("third" :: Text)]
           ]
    ]

-- | Assert that tokenizing a path failed with an embedding error.
shouldBePathError :: Either StoreError [PathToken] -> IO ()
shouldBePathError result =
  case result of
    Left StoreEmbeddingError {} -> pure ()
    Left other ->
      expectationFailure ("expected an embedding error, got " <> show other)
    Right tokens ->
      expectationFailure ("expected a path error, got " <> show tokens)
