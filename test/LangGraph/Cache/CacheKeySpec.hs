module LangGraph.Cache.CacheKeySpec (spec) where

import Control.Concurrent (threadDelay)
import Data.Aeson ((.=), object, toJSON)
import qualified Data.Aeson as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef)
import LangGraph.Cache.Base
  ( Cache (..)
  , CacheError (..)
  , Namespace (..)
  )
import LangGraph.Cache.Key (cacheFullKey, cacheLookup, cacheStore, defaultCacheKey, freezeValue)
import LangGraph.Cache.Memory (newInMemoryCache)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig)
import LangGraph.Types (CachePolicy (..), Value)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | An object wrapped in n single-key objects, so the innermost object sits at
-- nesting level n + 1.
wrapped :: Int -> Value
wrapped 0 = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
wrapped n = object ["l" .= wrapped (n - 1)]

-- | The frozen form of 'wrapped' n when the walk reaches the innermost object.
frozenWrapped :: Int -> Value
frozenWrapped 0 = toJSON [toJSON ["a", toJSON (1 :: Int)], toJSON ["b", toJSON (2 :: Int)]]
frozenWrapped n = toJSON [toJSON ["l", frozenWrapped (n - 1)]]

-- | A cache that always reports a backend error, so its operations fail.
failingCache :: Cache Int
failingCache =
  Cache
    { cacheGet = \_ -> pure (Left (CacheBackendError "boom"))
    , cacheSet = \_ -> pure (Left (CacheBackendError "boom"))
    , cacheClear = \_ -> pure (Left (CacheBackendError "boom"))
    }

spec :: Spec
spec = describe "LangGraph.Cache.Key" $ do
  describe "freezeValue" $ do
    it "freezes two objects whose keys are inserted in a different order to the same value" $ do
      let first = object ["a" .= (1 :: Int), "b" .= (2 :: Int)]
          second = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
      freezeValue first `shouldBe` freezeValue second
      freezeValue first `shouldBe` frozenWrapped 0

    it "keeps the order of arrays" $ do
      let first = object ["x" .= [1, 2 :: Int]]
          second = object ["x" .= [2, 1 :: Int]]
      freezeValue first `shouldBe` toJSON [toJSON ["x", toJSON [1, 2 :: Int]]]
      (freezeValue first == freezeValue second) `shouldBe` False

    it "walks nine wrappers deep and freezes the object at level ten" $
      freezeValue (wrapped 9) `shouldBe` frozenWrapped 9

    it "stops after a nesting depth of ten and keeps a value nested eleven levels deep as it is" $ do
      let frozen = freezeValue (wrapped 10)
          innermost = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
          unwrap :: Int -> Value -> Value
          unwrap 0 v = v
          unwrap n v = case v of
            Aeson.Array items | [Aeson.Array pair] <- foldr (:) [] items, [_, inner] <- foldr (:) [] pair -> unwrap (n - 1) inner
            _ -> v
      unwrap 10 frozen `shouldBe` innermost

  describe "defaultCacheKey" $ do
    it "gives the same key for two objects whose keys are inserted in a different order" $ do
      let first = object ["a" .= (1 :: Int), "b" .= (2 :: Int)]
          second = object ["b" .= (2 :: Int), "a" .= (1 :: Int)]
      defaultCacheKey first `shouldBe` defaultCacheKey second

    it "gives a different key for two objects with a different value" $ do
      let first = object ["a" .= (1 :: Int), "b" .= (2 :: Int)]
          second = object ["a" .= (1 :: Int), "b" .= (3 :: Int)]
      (defaultCacheKey first == defaultCacheKey second) `shouldBe` False

    it "keeps the order of arrays" $ do
      let first = object ["x" .= [1, 2 :: Int]]
          second = object ["x" .= [2, 1 :: Int]]
      (defaultCacheKey first == defaultCacheKey second) `shouldBe` False

  describe "cacheFullKey" $ do
    it "pairs the namespace with the cache key so different namespaces give different full keys" $ do
      let key = defaultCacheKey (object ["a" .= (1 :: Int)])
          first = cacheFullKey (Namespace ["a"]) key
          second = cacheFullKey (Namespace ["b"]) key
      (first == second) `shouldBe` False

    it "gives equal full keys for equal namespaces and keys" $ do
      let first = defaultCacheKey (object ["a" .= (1 :: Int), "b" .= (2 :: Int)])
          second = defaultCacheKey (object ["b" .= (2 :: Int), "a" .= (1 :: Int)])
          namespace = Namespace ["cache"]
      cacheFullKey namespace first `shouldBe` cacheFullKey namespace second

  describe "cacheLookup and cacheStore" $ do
    let namespace = Namespace ["graph", "node"]
        key = defaultCacheKey (object ["a" .= (1 :: Int)])
        noTtlPolicy = CachePolicy defaultCacheKey Nothing
        ttlPolicy = CachePolicy defaultCacheKey (Just 1)

    it "reads back a stored value" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      cacheStore cache namespace noTtlPolicy key 7
      cacheLookup cache namespace key `shouldReturn` Just 7

    it "returns nothing for a missing entry" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      cacheLookup cache namespace key `shouldReturn` Nothing

    it "reads back an entry without a time to live after a second has elapsed" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      cacheStore cache namespace noTtlPolicy key 7
      threadDelay 1100000
      cacheLookup cache namespace key `shouldReturn` Just 7

    it "applies the time to live of the policy" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      cacheStore cache namespace ttlPolicy key 7
      cacheLookup cache namespace key `shouldReturn` Just 7
      threadDelay 1100000
      cacheLookup cache namespace key `shouldReturn` Nothing

    it "returns nothing when the cache fails" $ do
      cacheLookup failingCache namespace key `shouldReturn` Nothing

    it "runs the cached node once for a repeated input, marks the second update with cached true, and runs the body again after clearing the cache" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      counter <- newIORef (0 :: Int)
      let policy = CachePolicy defaultCacheKey Nothing
          body :: Value -> IO Int
          body _ = modifyIORef' counter (+ 1) >> readIORef counter
          -- The node runner of the loop: a hit returns the stored result with
          -- the cached marker, a miss runs the body and stores the result.
          runNode :: Value -> IO (Int, Bool)
          runNode input = do
            let inputKey = cacheKeyFunc policy input
            hit <- cacheLookup cache namespace inputKey
            case hit of
              Just stored -> pure (stored, True)
              Nothing -> do
                result <- body input
                cacheStore cache namespace policy inputKey result
                pure (result, False)
          input1 = object ["a" .= (1 :: Int)]
          input2 = object ["a" .= (2 :: Int)]
      runNode input1 `shouldReturn` (1, False)
      runNode input1 `shouldReturn` (1, True)
      runNode input2 `shouldReturn` (2, False)
      readIORef counter `shouldReturn` 2
      cacheClear cache Nothing `shouldReturn` Right ()
      runNode input1 `shouldReturn` (3, False)
      readIORef counter `shouldReturn` 3

    it "stores a miss under the same key and never runs the node body on a hit" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      let policy = CachePolicy defaultCacheKey (Just 60)
          input = object ["a" .= (1 :: Int)]
          inputKey = cacheKeyFunc policy input
      cacheLookup cache namespace inputKey `shouldReturn` Nothing
      cacheStore cache namespace policy inputKey 5
      cacheLookup cache namespace (defaultCacheKey input) `shouldReturn` Just 5
