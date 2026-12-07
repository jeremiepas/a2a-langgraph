module LangChain.Core.EmbeddingsSpec (spec) where

import Data.Text (Text)
import LangChain.Core.Embeddings (Embeddings (..), embeddingFunction)
import Test.Hspec (Spec, describe, it, shouldBe)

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

-- | A stub embedding model of dimension three that identifies the text it
-- embeds, so a test can check the order of the vectors.
stubModel :: Embeddings
stubModel =
  Embeddings
    { embedDocuments = \texts -> pure (map vectorFor texts)
    , embedQuery = \text -> pure (vectorFor text)
    }

-- | A dimension-three vector that identifies the text it was made from.
vectorFor :: Text -> [Double]
vectorFor text = case text of
  "alpha" -> [1, 0, 0]
  "beta" -> [0, 1, 0]
  _ -> [0, 0, 1]
