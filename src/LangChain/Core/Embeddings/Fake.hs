-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | Fake embedding models for tests: a pseudo-random model and a deterministic
-- model seeded from the text.
--
-- This module ports @libs/core/langchain_core/embeddings/fake.py@ of
-- @langchain-core@ 1.8.6.
--
-- The pseudo-random model draws a new vector on every call, so it promises
-- nothing about the vector of a text across calls; the deterministic model
-- derives its seed from the SHA-256 digest of the text and gives the same vector
-- every time.
--
-- A similarity search compares vectors by cosine similarity and fails when every
-- score is not a number, as with the zero vector. A fake draw is a non-zero
-- vector in practice, but a test that needs a controlled search uses a fixed
-- non-zero vector rather than relying on a draw.
module LangChain.Core.Embeddings.Fake
  ( FakeEmbeddings (..)
  , fakeEmbeddingModel
  , DeterministicFakeEmbedding (..)
  , deterministicEmbeddingModel
  , deterministicSeed
  ) where

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import LangChain.Core.Embeddings (Embeddings (..))
import System.Random (StdGen, mkStdGen, newStdGen, randomRs)

-- | A fake embedding model of a fixed vector size that draws new pseudo-random
-- coordinates on every call.
data FakeEmbeddings = FakeEmbeddings
  { -- | The number of coordinates of each vector the model returns.
    fakeEmbeddingsSize :: !Int
  }

-- | Build the embedding model of a @FakeEmbeddings@.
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

-- | A deterministic fake embedding model of a fixed vector size whose vectors
-- are a pure function of the text.
data DeterministicFakeEmbedding = DeterministicFakeEmbedding
  { -- | The number of coordinates of each vector the model returns.
    deterministicFakeSize :: !Int
  }

-- | Build the embedding model of a @DeterministicFakeEmbedding@.
--
-- The document and query operations both derive a seed from the text with
-- 'deterministicSeed' and draw @deterministicFakeSize@ standard-normal
-- coordinates from a generator seeded by it. The same text therefore gives the
-- same vector on every call, and a document and a query of the same text agree.
deterministicEmbeddingModel :: DeterministicFakeEmbedding -> Embeddings
deterministicEmbeddingModel fake =
  Embeddings
    { embedDocuments = \texts -> pure (map seededVector texts)
    , embedQuery = \text -> pure (seededVector text)
    }
  where
    seededVector = drawSeededVector (deterministicFakeSize fake)

-- | Derive the seed of a text from its SHA-256 digest.
--
-- The digest is the UTF-8 encoding of the text read as an unsigned
-- big-endian integer, reduced modulo 100,000,000. The fold multiplies by 256
-- and reduces at every byte, which gives the same residue as reading the whole
-- digest and reducing once.
deterministicSeed :: Text -> Int
deterministicSeed text =
  ByteString.foldl' step 0 (SHA256.hash (encodeUtf8 text))
  where
    step seed byte = (seed * 256 + fromIntegral byte) `mod` seedModulus

-- | The modulus applied to the SHA-256 digest at every seed fold step.
seedModulus :: Int
seedModulus = 100000000

-- | Draw a vector of the given size of standard-normal coordinates.
drawVector :: Int -> IO [Double]
drawVector size = do
  generator <- newStdGen
  pure (take size (normalStream generator))

-- | Draw a vector of the given size of standard-normal coordinates from the
-- generator seeded by the text, so the vector is a pure function of the text.
drawSeededVector :: Int -> Text -> [Double]
drawSeededVector size text =
  take size (normalStream (mkStdGen (deterministicSeed text)))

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
