module LangChain.Core.Embeddings.FakeSpec (spec) where

import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.Fake
  ( FakeEmbeddings (..)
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
