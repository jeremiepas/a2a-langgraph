-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | Fake embedding models for tests: a pseudo-random model and a deterministic
-- model seeded from the text.
module LangChain.Core.Embeddings.Fake
  ( FakeEmbeddings (..)
  , fakeEmbeddingModel
  ) where

import LangChain.Core.Embeddings (Embeddings (..))
import System.Random (StdGen, newStdGen, randomRs)

-- | A fake embedding model of a fixed vector size that draws new pseudo-random
-- coordinates on every call.
data FakeEmbeddings = FakeEmbeddings
  { -- | The number of coordinates of each vector the model returns.
    fakeEmbeddingsSize :: !Int
  }

-- | Build the embedding model of a 'FakeEmbeddings'.
--
-- The document and query operations both draw @fakeEmbeddingsSize@ new
-- standard-normal coordinates per call, so the same text does not necessarily
-- give the same vector twice.
fakeEmbeddingModel :: FakeEmbeddings -> Embeddings
fakeEmbeddingModel fake =
  Embeddings
    { embedDocuments = \texts -> mapM (const (drawVector (fakeEmbeddingsSize fake))) texts
    , embedQuery = \_ -> drawVector (fakeEmbeddingsSize fake)
    }

-- | Draw a vector of the given size of standard-normal coordinates.
drawVector :: Int -> IO [Double]
drawVector size = do
  generator <- newStdGen
  pure (take size (normalStream generator))

-- | An endless stream of standard-normal values from a generator, using the
-- Box-Muller transform over pairs of uniform values.
normalStream :: StdGen -> [Double]
normalStream generator = go (randomRs (0, 1) generator)
  where
    go (first : second : rest) =
      let radius = sqrt (-2 * log (avoidZero first))
       in (radius * cos (2 * pi * second)) : go rest
    go _ = []

-- | Keep a uniform value away from zero so that its logarithm is finite.
avoidZero :: Double -> Double
avoidZero value
  | value <= 0 = 1e-12
  | value >= 1 = 1 - 1e-12
  | otherwise = value
