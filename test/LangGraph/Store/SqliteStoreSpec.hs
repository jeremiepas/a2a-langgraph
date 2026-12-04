module LangGraph.Store.SqliteStoreSpec (spec) where

import Data.Text (Text)
import Database.SQLite.Simple (Only (..), query_, withConnection)
import LangGraph.Store.Base (IndexConfig (..))
import LangGraph.Store.Sqlite (sqliteSetup)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the SQLite set-up and its migration tables.
spec :: Spec
spec = describe "LangGraph.Store.Sqlite.sqliteSetup" $ do
  it "setupTwice: runs the set-up twice on a new database without failing" $
    withConnection ":memory:" $ \connection -> do
      sqliteSetup connection (Just indexConfiguration)
      sqliteSetup connection (Just indexConfiguration)
      storeRows <-
        query_ connection "SELECT COUNT(*) FROM store_migrations" :: IO [Only Int]
      map fromOnly storeRows `shouldBe` [5]
      vectorRows <-
        query_ connection "SELECT COUNT(*) FROM vector_migrations" :: IO [Only Int]
      map fromOnly vectorRows `shouldBe` [1]
      tables <-
        query_ connection
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('store', 'store_vectors') ORDER BY name" ::
          IO [Only Text]
      map fromOnly tables `shouldBe` ["store", "store_vectors"]

  it "migrationVersions: records five store and one vector migration and creates both tables" $
    withConnection ":memory:" $ \connection -> do
      sqliteSetup connection (Just indexConfiguration)
      storeVersions <-
        query_ connection
          "SELECT version FROM store_migrations ORDER BY version" ::
          IO [Only Int]
      map fromOnly storeVersions `shouldBe` [0 .. 4]
      vectorVersions <-
        query_ connection
          "SELECT version FROM vector_migrations ORDER BY version" ::
          IO [Only Int]
      map fromOnly vectorVersions `shouldBe` [0]
      tables <-
        query_ connection
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('store', 'store_vectors') ORDER BY name" ::
          IO [Only Text]
      map fromOnly tables `shouldBe` ["store", "store_vectors"]

-- | An index configuration whose embedding function is never called by the
-- set-up; only its presence enables the vector migrations.
indexConfiguration :: IndexConfig
indexConfiguration =
  IndexConfig
    { indexDims = 2
    , indexEmbed = \texts -> pure (map (const [1, 0]) texts)
    , indexFields = ["$"]
    }
