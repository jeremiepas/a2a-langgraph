module LangChain.Core.EmbeddingsSpec (spec) where

import Data.Text (Text)
import LangChain.Core.Embeddings (Embeddings (..), embeddingFunction)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

-- | The tests of the embedding model interface.
spec :: Spec
spec =
  describe "Embedding a list of texts and a query" $ do
    it "embeds two texts as two ordered vectors of dimension three" $ do
      vectors <- embedDocuments stubModel ["alpha", "beta"]
      vectors `shouldBe` [vectorFor "alpha", vectorFor "beta"]
      length vectors `shouldBe` 2
      map length vectors `shouldBe` [3, 3]
      documents <- embeddingFunction stubModel ["alpha", "beta"]
      documents `shouldBe` vectors

    it "embeds a query as one vector, not a list of vectors" $ do
      vector <- embedQuery stubModel "alpha"
      vector `shouldBe` vectorFor "alpha"
      length vector `shouldBe` 3

    it "keeps a query operation that differs from the document operation" $ do
      vectors <- embedDocuments differingModel ["alpha", "beta", "gamma"]
      length vectors `shouldBe` 3
      map length vectors `shouldBe` [3, 3, 3]
      vectors `shouldBe` [vectorFor "alpha", vectorFor "beta", vectorFor "gamma"]
      vector <- embedQuery differingModel "alpha"
      vector `shouldBe` queryVectorFor "alpha"
      vector `shouldNotBe` vectorFor "alpha"

-- | A stub embedding model of dimension three that identifies the text it
-- embeds, so a test can check the order of the vectors.
stubModel :: Embeddings
stubModel =
  Embeddings
    { embedDocuments = \texts -> pure (map vectorFor texts)
    , embedQuery = \text -> pure (vectorFor text)
    }

-- | A stub embedding model whose query operation differs from its document
-- operation, so a test can check that the two fields are independent. Both
-- operations still return one dimension-three vector per text.
differingModel :: Embeddings
differingModel =
  Embeddings
    { embedDocuments = \texts -> pure (map vectorFor texts)
    , embedQuery = \text -> pure (queryVectorFor text)
    }

-- | A dimension-three vector that identifies the text it was made from.
vectorFor :: Text -> [Double]
vectorFor text = case text of
  "alpha" -> [1, 0, 0]
  "beta" -> [0, 1, 0]
  _ -> [0, 0, 1]

-- | A dimension-three query vector that is deliberately different from the
-- document vector of the same text.
queryVectorFor :: Text -> [Double]
queryVectorFor = map (+ 10) . vectorFor
