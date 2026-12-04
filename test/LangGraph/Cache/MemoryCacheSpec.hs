module LangGraph.Cache.MemoryCacheSpec (spec) where

import Control.Concurrent (threadDelay)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Cache.Base
  ( Cache (..)
  , CacheError (..)
  , FullKey
  , Namespace (..)
  )
import LangGraph.Cache.Memory (newInMemoryCache)
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , defaultSerdeConfig
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.JsonPlus (recordSerdeTags)
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )

-- | A full key under the @graph@ namespace, as the cache scenarios write them.
fullKey :: Text -> Text -> FullKey
fullKey namespace name =
  (Namespace [Text.pack "graph", namespace], name)

-- | A full key under exactly the given namespace segments.
fullKeyIn :: [Text] -> Text -> FullKey
fullKeyIn segments name = (Namespace segments, name)

-- | Wait past the one-second time to live used by the expiry scenarios.
waitPastOneSecond :: IO ()
waitPastOneSecond = threadDelay 1100000

-- | A record with a mutable field, so the caller can change its value after
-- writing it.
newtype CachedRecord = CachedRecord
  { cachedCount :: IORef Int
  }

-- | Read the mutable field for the serializer.
readCachedCount :: IORef Int -> Int
readCachedCount ref = unsafePerformIO (readIORef ref)
{-# NOINLINE readCachedCount #-}

-- | Build a record whose mutable field holds the decoded count.
newCachedRecord :: Int -> CachedRecord
newCachedRecord count = unsafePerformIO (CachedRecord <$> newIORef count)
{-# NOINLINE newCachedRecord #-}

-- | The serializer declaration of 'CachedRecord'.
instance SerdeType CachedRecord where
  serdeTag _ = TypeTag "tests.CachedRecord"
  serdeTags _ =
    recordSerdeTags
      (serdeTag (Proxy @CachedRecord))
      [serdeTags (Proxy @Int)]
  serdeEncode record = serdeEncode (readCachedCount (cachedCount record))
  serdeDecode bytes = newCachedRecord <$> serdeDecode bytes

-- | The serializer configuration that accepts 'CachedRecord'.
cachedRecordConfig :: SerdeConfig
cachedRecordConfig =
  withAllowedTags (serdeTags (Proxy @CachedRecord)) defaultSerdeConfig

-- | A record whose serializer writes a payload its decoder rejects, standing in
-- for an entry whose stored bytes were corrupted.
newtype CorruptRecord = CorruptRecord
  { corruptCount :: Int
  }
  deriving stock (Eq, Show)

-- | The serializer declaration of 'CorruptRecord': it writes the bytes
-- @not-cbor@ and refuses to read them back.
instance SerdeType CorruptRecord where
  serdeTag _ = TypeTag "tests.CorruptRecord"
  serdeTags _ =
    recordSerdeTags
      (serdeTag (Proxy @CorruptRecord))
      [serdeTags (Proxy @Int)]
  serdeEncode _ = "not-cbor"
  serdeDecode _ = Left "stored payload is not valid CBOR"

-- | The serializer configuration that accepts 'CorruptRecord'.
corruptRecordConfig :: SerdeConfig
corruptRecordConfig =
  withAllowedTags (serdeTags (Proxy @CorruptRecord)) defaultSerdeConfig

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

  describe "namespaces" $ do
    it "keeps the same key in two namespaces apart" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache (Map Text Int))
      let firstKey =
            fullKeyIn
              [Text.pack "graph1", Text.pack "node"]
              (Text.pack "same_key")
          secondKey =
            fullKeyIn
              [Text.pack "graph2", Text.pack "node"]
              (Text.pack "same_key")
          firstValue = Map.singleton (Text.pack "graph") 1
          secondValue = Map.singleton (Text.pack "graph") 2
      cacheSet
        cache
        ( Map.fromList
            [ (firstKey, (firstValue, Nothing))
            , (secondKey, (secondValue, Nothing))
            ]
        )
        `shouldReturn` Right ()
      cacheGet cache [firstKey, secondKey]
        `shouldReturn` Right
          ( Map.fromList
              [ (firstKey, firstValue)
              , (secondKey, secondValue)
              ]
          )

    it "clears one namespace and leaves the other" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache Int)
      let graph1Namespace = Namespace [Text.pack "graph1", Text.pack "node"]
          graph2Namespace = Namespace [Text.pack "graph2", Text.pack "node"]
          graph1Key = (graph1Namespace, Text.pack "key")
          graph2Key = (graph2Namespace, Text.pack "key")
      cacheSet
        cache
        ( Map.fromList
            [ (graph1Key, (1, Nothing))
            , (graph2Key, (2, Nothing))
            ]
        )
        `shouldReturn` Right ()
      cacheClear
        cache
        ( Just
            [ graph1Namespace
            , Namespace [Text.pack "graph1", Text.pack "other"]
            ]
        )
        `shouldReturn` Right ()
      cacheGet cache [graph1Key] `shouldReturn` Right Map.empty
      cacheGet cache [graph2Key]
        `shouldReturn` Right (Map.singleton graph2Key 2)

  describe "serialized values" $ do
    it "keeps the value written after the caller changes its record" $ do
      cache <- newInMemoryCache cachedRecordConfig :: IO (Cache CachedRecord)
      let key =
            fullKeyIn
              [Text.pack "graph", Text.pack "node"]
              (Text.pack "record_key")
      count <- newIORef 1
      cacheSet cache (Map.singleton key (CachedRecord count, Nothing))
        `shouldReturn` Right ()
      writeIORef count 2
      result <- cacheGet cache [key]
      case result of
        Left err ->
          expectationFailure ("unexpected cache error: " <> show err)
        Right entries ->
          case Map.lookup key entries of
            Nothing -> expectationFailure "expected the record in the cache"
            Just (CachedRecord storedCount) ->
              readIORef storedCount `shouldReturn` 1

    it "reports the blocked-type error when the stored type is outside the allowlist" $ do
      cache <- newInMemoryCache defaultSerdeConfig :: IO (Cache CachedRecord)
      let key =
            fullKeyIn
              [Text.pack "graph", Text.pack "node"]
              (Text.pack "blocked_key")
      count <- newIORef 1
      cacheSet cache (Map.singleton key (CachedRecord count, Nothing))
        `shouldReturn` Right ()
      result <- cacheGet cache [key]
      case result of
        Left (CacheDecodeError failedKey (BlockedType tag)) ->
          (failedKey, tag) `shouldBe` (key, TypeTag "tests.CachedRecord")
        _ -> expectationFailure "expected a blocked-type cache error"

    it "reports a corrupted payload with the full key and the decode failure" $ do
      cache <- newInMemoryCache corruptRecordConfig :: IO (Cache CorruptRecord)
      let key =
            fullKeyIn
              [Text.pack "graph", Text.pack "node"]
              (Text.pack "corrupt_key")
      cacheSet cache (Map.singleton key (CorruptRecord 1, Nothing))
        `shouldReturn` Right ()
      result <- cacheGet cache [key]
      result
        `shouldSatisfy` \case
          Left (CacheDecodeError failedKey (DecodeFailed tag reason)) ->
            failedKey == key
              && tag == TypeTag "tests.CorruptRecord"
              && reason == "stored payload is not valid CBOR"
          _ -> False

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
