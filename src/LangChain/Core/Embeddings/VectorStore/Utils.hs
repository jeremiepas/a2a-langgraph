-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The vector helpers of the store: cosine similarity of matrices and the
-- maximal marginal relevance selection.
--
-- This module ports @libs/core/langchain_core/vectorstores/utils.py@ of
-- @langchain-core@ 1.8.6.
--
-- The cosine similarity of a row with the zero vector is not a number. When
-- every computed score is not a number, as when the only row compared is the
-- zero vector, the helper fails with 'CosineAllNaN' rather than return a score.
-- A search therefore fails on a zero vector whenever no score is finite, and a
-- model must not return one for a search to succeed.
module LangChain.Core.Embeddings.VectorStore.Utils
  ( CosineError (..)
  , cosineSimilarityMatrix
  , cosineSimilarity
  , maximalMarginalRelevance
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

-- | Select the indices of a list of candidate vectors by maximal marginal
-- relevance.
--
-- The first index is the candidate with the highest cosine similarity to the
-- query. Each next index maximizes
-- @lambda_mult * similarity(query, candidate) - (1 - lambda_mult) * max
-- similarity(candidate, already selected)@, and equal scores choose the lowest
-- index. The selection stops at @min k (length candidates)@, so a large @k@
-- returns every candidate and a @k@ of zero or less returns nothing. A failure
-- of either cosine call, such as a zero query vector, is propagated.
maximalMarginalRelevance :: [Double] -> [[Double]] -> Double -> Int -> Either CosineError [Int]
maximalMarginalRelevance query candidates lambdaMult k
  | k <= 0 || null candidates = Right []
  | otherwise = do
      queryScores <- cosineSimilarity query candidates
      case firstMaximumIndex queryScores of
        Nothing -> Right []
        Just firstIndex -> do
          rest <- selectNext queryScores [firstIndex] (min k (length candidates) - 1)
          Right (firstIndex : rest)
  where
    indices = [0 .. length candidates - 1]

    selectNext _ _ 0 = Right []
    selectNext queryScores selected remaining = do
      scored <-
        traverse
          (scoreCandidate queryScores selected)
          (filter (`notElem` selected) indices)
      case firstMaximumIndex (map snd scored) of
        Nothing -> Right []
        Just position -> do
          let nextIndex = fst (scored !! position)
          rest <- selectNext queryScores (selected ++ [nextIndex]) (remaining - 1)
          Right (nextIndex : rest)

    scoreCandidate queryScores selected index = do
      redundancy <- redundancyOf index selected
      Right
        ( index
        , lambdaMult * (queryScores !! index) - (1 - lambdaMult) * redundancy
        )

    redundancyOf _ [] = Right 0
    redundancyOf index selected = do
      similarities <-
        cosineSimilarity (candidates !! index) [candidates !! j | j <- selected]
      case similarities of
        [] -> Right 0
        _ -> Right (maximum similarities)

-- | The first index whose score is maximal, or 'Nothing' for an empty list.
-- The comparison is strict, so an equal score keeps the lowest index.
firstMaximumIndex :: [Double] -> Maybe Int
firstMaximumIndex [] = Nothing
firstMaximumIndex (firstScore : restScores) =
  Just (snd (foldl keepFirstMaximum (firstScore, 0) (zip restScores [1 ..])))
  where
    keepFirstMaximum best@(bestScore, _) (score, index)
      | score > bestScore = (score, index)
      | otherwise = best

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
