module LangChain.Core.Embeddings.VectorStore.UtilsSpec (spec) where

import LangChain.Core.Embeddings.VectorStore.Utils
  ( CosineError (..)
  , cosineSimilarity
  , cosineSimilarityMatrix
  , maximalMarginalRelevance
  )
import Test.Hspec (Expectation, Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the vector helpers.
spec :: Spec
spec = do
  describe "Maximal marginal relevance selection" $ do
    it "selects indices 0, 2, 1 for candidate vectors [[1,0],[1,0],[0,1]]" $ do
      maximalMarginalRelevance [1, 0] [[1, 0], [1, 0], [0, 1]] 0.1 3
        `shouldBe` Right [0, 2, 1]

    it "returns [] for k 0 and all three indices [0,2,1] for k 5" $ do
      maximalMarginalRelevance [1, 0] [[1, 0], [1, 0], [0, 1]] 0.1 0
        `shouldBe` Right []
      maximalMarginalRelevance [1, 0] [[1, 0], [1, 0], [0, 1]] 0.1 5
        `shouldBe` Right [0, 2, 1]

    it "breaks an equal score by the lowest index" $ do
      maximalMarginalRelevance [1, 0] [[1, 0], [0, 1], [0, -1]] 0.5 2
        `shouldBe` Right [0, 1]

    it "propagates a CosineError from the similarity calls" $ do
      maximalMarginalRelevance [0, 0] [[1, 0], [0, 1]] 0.5 2
        `shouldBe` Left CosineAllNaN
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

    it "returns CosineDimensionMismatch for widths two and three" $ do
      cosineSimilarityMatrix [[1, 2]] [[1, 2, 3]]
        `shouldBe` Left
          CosineDimensionMismatch
            { cosineRowsX = 1
            , cosineColumnsX = 2
            , cosineRowsY = 1
            , cosineColumnsY = 3
            }

    it "returns CosineAllNaN for a zero row" $ do
      cosineSimilarityMatrix [[0, 0, 0]] [[1, 2, 3]]
        `shouldBe` Left CosineAllNaN

    it "turns one non-finite score into zero and keeps the other finite scores" $ do
      cosineSimilarityMatrix [[0, 0], [1, 0]] [[1, 0]]
        `shouldBe` Right [[0], [1]]

    it "returns [[1,0]] at both the 1e6 and the 1e-10 scale within 1e-12" $ do
      let candidateMatrix = [[1000000, 1000000], [1000000, -1000000]]
          largeQuery = [[1000000, 1000000]]
          smallQuery = [[0.0000000001, 0.0000000001]]
          expected = [[1, 0]]
      scoresApproximately expected (cosineSimilarityMatrix largeQuery candidateMatrix)
      scoresApproximately expected (cosineSimilarityMatrix smallQuery candidateMatrix)

    it "returns Right [] for cosineSimilarity with no candidate rows" $ do
      cosineSimilarity [1, 2, 3] [] `shouldBe` Right []

-- | Assert that a matrix of cosine scores matches the expected matrix to
-- within an absolute tolerance of @1e-12@.
scoresApproximately :: [[Double]] -> Either CosineError [[Double]] -> Expectation
scoresApproximately expected actual =
  case actual of
    Left err -> expectationFailure ("unexpected cosine error: " ++ show err)
    Right rows
      | aligned expected rows -> pure ()
      | otherwise ->
          expectationFailure $
            "expected " ++ show expected ++ " within 1e-12, but got " ++ show rows
  where
    aligned expectedRows actualRows =
      length expectedRows == length actualRows
        && and
          ( zipWith
              ( \expectedRow actualRow ->
                  length expectedRow == length actualRow
                    && and (zipWith (\want got -> abs (want - got) <= 1e-12) expectedRow actualRow)
              )
              expectedRows
              actualRows
          )
