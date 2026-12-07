module LangChain.Core.Embeddings.VectorStore.UtilsSpec (spec) where

import LangChain.Core.Embeddings.VectorStore.Utils
  ( cosineSimilarity
  , cosineSimilarityMatrix
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the vector helpers.
spec :: Spec
spec = do
  describe "Maximal marginal relevance selection" $ do
    pure ()
  describe "Cosine similarity of matrices" $ do
    it "returns [[1,0],[0,1]] for the identity matrix and [[-1]] for opposite rows" $ do
      cosineSimilarityMatrix [[1, 0], [0, 1]] [[1, 0], [0, 1]]
        `shouldBe` Right [[1, 0], [0, 1]]
      cosineSimilarityMatrix [[1, 2, 3]] [[-1, -2, -3]]
        `shouldBe` Right [[-1]]

    it "returns [[]] when the first matrix is empty with an empty or a non-empty second matrix" $ do
      cosineSimilarityMatrix [] [] `shouldBe` Right [[]]
      cosineSimilarityMatrix [] [[1, 2, 3]] `shouldBe` Right [[]]

    it "keeps the signs for [[5],[-3]] against [[2],[-1],[4]]" $ do
      cosineSimilarityMatrix [[5], [-3]] [[2], [-1], [4]]
        `shouldBe` Right [[1, -1, 1], [-1, 1, -1]]

    it "returns Right [] for cosineSimilarity with no candidate rows" $ do
      cosineSimilarity [1, 2, 3] [] `shouldBe` Right []
