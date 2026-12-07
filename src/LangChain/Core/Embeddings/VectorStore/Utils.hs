-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The vector helpers of the store: cosine similarity of matrices and the
-- maximal marginal relevance selection.
module LangChain.Core.Embeddings.VectorStore.Utils
  ( CosineError (..)
  , cosineSimilarityMatrix
  , cosineSimilarity
  ) where

-- | A failure of a cosine helper.
data CosineError
  = -- | The two matrices do not have the same width, or a matrix has rows of
    -- different widths.
    CosineDimensionMismatch
      { -- | The number of rows of the first matrix.
        cosineRowsX :: !Int
      , -- | The number of columns of the first matrix.
        cosineColumnsX :: !Int
      , -- | The number of rows of the second matrix.
        cosineRowsY :: !Int
      , -- | The number of columns of the second matrix.
        cosineColumnsY :: !Int
      }
  | -- | Every score is not a number, as when a row is the zero vector.
    CosineAllNaN
  deriving stock (Eq, Show)

-- | Compute the row-wise cosine similarity of two matrices of equal width.
--
-- The first matrix with @n@ rows and the second with @k@ rows give @n * k@
-- scores, where a score is the dot product of the two rows divided by the
-- product of their lengths. When either matrix has no rows the result is a
-- matrix with one empty row. A width mismatch fails with
-- 'CosineDimensionMismatch'. A score that is not finite becomes @0@, and when
-- every score is not a number the helper fails with 'CosineAllNaN'. A finite
-- score lies between @-1@ and @1@ and does not depend on the scale of the
-- vectors.
cosineSimilarityMatrix :: [[Double]] -> [[Double]] -> Either CosineError [[Double]]
cosineSimilarityMatrix matrixX matrixY
  | null matrixX || null matrixY = Right [[]]
  | widthX /= widthY
      || not (uniformWidth widthX matrixX)
      || not (uniformWidth widthY matrixY) =
      Left
        CosineDimensionMismatch
          { cosineRowsX = length matrixX
          , cosineColumnsX = widthX
          , cosineRowsY = length matrixY
          , cosineColumnsY = widthY
          }
  | all isNaN (concat rawScores) = Left CosineAllNaN
  | otherwise = Right (map (map sanitizeScore) rawScores)
  where
    widthX = rowWidth matrixX
    widthY = rowWidth matrixY
    rawScores = [[rawScore rowX rowY | rowY <- matrixY] | rowX <- matrixX]

-- | Compute the cosine similarity of one query vector against a matrix of
-- candidate vectors.
--
-- This is the one-row convenience of 'cosineSimilarityMatrix': the query is
-- wrapped in a matrix of one row and the single result row is unwrapped. An
-- empty candidate matrix gives @Right []@.
cosineSimilarity :: [Double] -> [[Double]] -> Either CosineError [Double]
cosineSimilarity query candidates =
  case cosineSimilarityMatrix [query] candidates of
    Left err -> Left err
    Right (scores : _) -> Right scores
    Right [] -> Right []

-- | The width of a matrix, taken from its first row, or @0@ without rows.
rowWidth :: [[Double]] -> Int
rowWidth [] = 0
rowWidth (firstRow : _) = length firstRow

-- | Whether every row of a matrix holds the given number of coordinates.
uniformWidth :: Int -> [[Double]] -> Bool
uniformWidth width = all ((== width) . length)

-- | The cosine similarity of two rows before the non-finite scores are
-- sanitized.
rawScore :: [Double] -> [Double] -> Double
rawScore rowX rowY = dotProduct rowX rowY / (euclideanNorm rowX * euclideanNorm rowY)

-- | The dot product of two rows, truncated to their common length.
dotProduct :: [Double] -> [Double] -> Double
dotProduct left right = sum (zipWith (*) left right)

-- | The Euclidean length of a row.
euclideanNorm :: [Double] -> Double
euclideanNorm row = sqrt (dotProduct row row)

-- | Replace a non-finite score by @0@ and clamp a finite score to @[-1, 1]@,
-- so that floating-point rounding cannot leave the documented range.
sanitizeScore :: Double -> Double
sanitizeScore score
  | isNaN score || isInfinite score = 0
  | score < -1 = -1
  | score > 1 = 1
  | otherwise = score
