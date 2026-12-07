module LangChain.Core.Embeddings.VectorStore.InMemorySpec (spec) where

import Data.IORef (readIORef)
import Data.Map.Strict qualified as Map
import LangChain.Core.Embeddings (Embeddings (..))
import LangChain.Core.Embeddings.Fake
  ( DeterministicFakeEmbedding (..)
  , deterministicEmbeddingModel
  )
import LangChain.Core.Embeddings.VectorStore.InMemory
  ( addDocuments
  , newInMemoryVectorStore
  , storeEmbeddingModel
  , storeEntries
  )
import LangChain.Core.Embeddings.VectorStore.Types (Document (..), VectorEntry (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the in-memory vector store.
spec :: Spec
spec = do
  describe "The in-memory store and its entries" $ do
    it "stores hello with the vector the model gives, the text hello and empty metadata" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      identifiers <-
        addDocuments store [Document (Just "1") "hello" Map.empty] Nothing
      identifiers `shouldBe` ["1"]
      expectedVectors <- embedDocuments model ["hello"]
      entries <- readIORef (storeEntries store)
      case expectedVectors of
        expectedVector : _ ->
          Map.lookup "1" entries
            `shouldBe` Just (VectorEntry "1" expectedVector "hello" Map.empty)
        [] -> expectationFailure "the model returned no vector for hello"

    it "exposes the embedding model the store was created with" $ do
      let model = deterministicEmbeddingModel (DeterministicFakeEmbedding 3)
      store <- newInMemoryVectorStore model
      exposedVector <- embedQuery (storeEmbeddingModel store) "hello"
      expectedVector <- embedQuery model "hello"
      exposedVector `shouldBe` expectedVector
  describe "Adding documents, texts and metadata" $ do
    pure ()
  describe "Delete by identifier" $ do
    pure ()
  describe "Get documents by identifier" $ do
    pure ()
  describe "Similarity search" $ do
    pure ()
  describe "Similarity search with scores" $ do
    pure ()
  describe "Filtering a search" $ do
    pure ()
  describe "Maximal marginal relevance search" $ do
    pure ()
  describe "Saving and loading the store" $ do
    pure ()
