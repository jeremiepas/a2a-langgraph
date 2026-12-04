module LangGraph.Cache.MemoryCacheSpec (spec) where

import Control.Concurrent (threadDelay)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Cache.Base (Cache (..), FullKey, Namespace (..))
import LangGraph.Cache.Memory (newInMemoryCache)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig)
import Test.Hspec (Spec, describe, it, shouldReturn)

-- | A full key under the @graph@ namespace, as the cache scenarios write them.
fullKey :: Text -> Text -> FullKey
fullKey namespace name =
  (Namespace [Text.pack "graph", namespace], name)

-- | Wait past the one-second time to live used by the expiry scenarios.
waitPastOneSecond :: IO ()
waitPastOneSecond = threadDelay 1100000

-- | The tests of the in-memory task cache.
spec :: Spec
spec = describe "LangGraph.Cache.Memory" $ do
  describe "cacheGet, cacheSet and cacheClear" $ do
    it "reads both entries and clears all of them" $ do
      cache <- newInMemoryCache defaultSerdeConfig
      let firstKey = fullKey (Text.pack "node1") (Text.pack "key1")
          secondKey = fullKey (Text.pack "node2") (Text.pack "key2")
          entries =
            Map.fromList
              [ (firstKey, (1 :: Int, Nothing))
              , (secondKey, (2, Nothing))
              ]
      cacheSet cache entries `shouldReturn` Right ()
      cacheGet cache [firstKey, secondKey]
        `shouldReturn` Right (Map.fromList [(firstKey, 1), (secondKey, 2)])
      cacheClear cache Nothing `shouldReturn` Right ()
      cacheGet cache [firstKey, secondKey] `shouldReturn` Right Map.empty

    it "returns an empty map for an empty list of keys" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      cacheGet cache [] `shouldReturn` Right Map.empty

  describe "time to live" $ do
    it "expires an entry with a one-second time to live" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      let key = fullKey (Text.pack "node") (Text.pack "ttl_key")
      cacheSet cache (Map.singleton key (7, Just 1)) `shouldReturn` Right ()
      cacheGet cache [key] `shouldReturn` Right (Map.singleton key 7)
      waitPastOneSecond
      cacheGet cache [key] `shouldReturn` Right Map.empty

    it "keeps an entry that has no time to live" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      let key = fullKey (Text.pack "node") (Text.pack "persistent_key")
      cacheSet cache (Map.singleton key (9, Nothing)) `shouldReturn` Right ()
      waitPastOneSecond
      cacheGet cache [key] `shouldReturn` Right (Map.singleton key 9)
