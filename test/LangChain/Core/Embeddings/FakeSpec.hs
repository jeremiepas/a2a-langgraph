module LangChain.Core.Embeddings.FakeSpec (spec) where

import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.Fake
  ( DeterministicFakeEmbedding (..)
  , FakeEmbeddings (..)
  , deterministicEmbeddingModel
  , deterministicSeed
  , fakeEmbeddingModel
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

-- | The tests of the fake embedding models.
spec :: Spec
spec = do
  describe "Fake embeddings for tests" $ do
    it "draws three vectors of size four and a query vector of size four" $ do
      let model = fakeEmbeddingModel (FakeEmbeddings 4)
      vectors <- embedDocuments model ["a", "b", "c"]
      length vectors `shouldBe` 3
      map length vectors `shouldBe` [4, 4, 4]
      vector <- embedQuery model "a"
      length vector `shouldBe` 4

    it "draws a new vector on a second call" $ do
      let model = fakeEmbeddingModel (FakeEmbeddings 4)
      first <- embedDocuments model ["a"]
      second <- embedDocuments model ["a"]
      map length first `shouldBe` [4]
      map length second `shouldBe` [4]
      first `shouldNotBe` second
  describe "Deterministic fake embeddings" $ do
    it "has equal seeds for equal texts and different seeds for different texts" $ do
      deterministicSeed "Hello world!" `shouldBe` deterministicSeed "Hello world!"
      deterministicSeed "Hello world!" `shouldNotBe` deterministicSeed "Goodbye world!"

    it "returns the same size-ten vector for Hello world twice and a different one for Goodbye world" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 10)
      first <- embedQuery model "Hello world!"
      second <- embedQuery model "Hello world!"
      other <- embedQuery model "Goodbye world!"
      length first `shouldBe` 10
      second `shouldBe` first
      other `shouldNotBe` first

    it "gives a document vector equal to the query vector for the same text and differs when the second text changes" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 10)
      documents <- embedDocuments model ["Hello world!", "Hello world!"]
      query <- embedQuery model "Hello world!"
      length documents `shouldBe` 2
      map length documents `shouldBe` [10, 10]
      documents `shouldBe` [query, query]
      changed <- embedDocuments model ["Hello world!", "Goodbye world!"]
      changed `shouldNotBe` documents

    it "embeds a two-text list deterministically and changes it only at the changed text" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 10)
      first <- embedDocuments model ["Hello world!", "Hello world!"]
      second <- embedDocuments model ["Hello world!", "Hello world!"]
      changed <- embedDocuments model ["Hello world!", "Goodbye world!"]
      second `shouldBe` first
      changed `shouldNotBe` first
      take 1 changed `shouldBe` take 1 first
      drop 1 changed `shouldNotBe` drop 1 first
