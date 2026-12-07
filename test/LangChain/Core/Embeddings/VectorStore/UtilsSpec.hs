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
    it "Diversity beats an identical duplicate" $ do
      maximalMarginalRelevance [1, 0] [[1, 0], [1, 0], [0, 1]] 0.1 3
        `shouldBe` Right [0, 2, 1]

    it "Zero or a large k" $ do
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
    it "Orthogonal, identical and opposite vectors" $ do
      cosineSimilarityMatrix [[1, 0], [0, 1]] [[1, 0], [0, 1]]
        `shouldBe` Right [[1, 0], [0, 1]]
      cosineSimilarityMatrix [[1, 2, 3]] [[-1, -2, -3]]
        `shouldBe` Right [[-1]]

    it "An empty matrix gives one empty row" $ do
      cosineSimilarityMatrix [] [] `shouldBe` Right [[]]
      cosineSimilarityMatrix [] [[1, 2, 3]] `shouldBe` Right [[]]

    it "One-dimensional vectors keep their signs" $ do
      cosineSimilarityMatrix [[5], [-3]] [[2], [-1], [4]]
        `shouldBe` Right [[1, -1, 1], [-1, 1, -1]]

    it "Different widths are refused" $ do
      cosineSimilarityMatrix [[1, 2]] [[1, 2, 3]]
        `shouldBe` Left
          CosineDimensionMismatch
            { cosineRowsX = 1
            , cosineColumnsX = 2
            , cosineRowsY = 1
            , cosineColumnsY = 3
            }

    it "A zero vector is refused" $ do
      cosineSimilarityMatrix [[0, 0, 0]] [[1, 2, 3]]
        `shouldBe` Left CosineAllNaN

    it "turns one non-finite score into zero and keeps the other finite scores" $ do
      cosineSimilarityMatrix [[0, 0], [1, 0]] [[1, 0]]
        `shouldBe` Right [[0], [1]]

    it "Large and small values keep the same score" $ do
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
