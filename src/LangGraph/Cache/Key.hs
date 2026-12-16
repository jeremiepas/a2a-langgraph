-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The key of a cache entry.
module LangGraph.Cache.Key (cacheFullKey, cacheLookup, cacheStore, freezeValue, defaultCacheKey) where

import Codec.CBOR.Encoding
  ( Encoding
  , encodeBool
  , encodeDouble
  , encodeInteger
  , encodeListLen
  , encodeMapLen
  , encodeNull
  , encodeString
  )
import Codec.CBOR.Write (toStrictByteString)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString.Base64 qualified as Base64
import Data.List (sortOn)
import qualified Data.Map as Map
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Vector as Vector
import LangGraph.Cache.Base (Cache (..), FullKey, Namespace)
import LangGraph.Types (CacheKey (CacheKey), CachePolicy (..), Value)

-- | The nesting depth after which 'freezeValue' stops walking a value.
freezeDepth :: Int
freezeDepth = 10

-- | Freeze a value into its canonical form, following @_freeze@ of the Python
-- source.
--
-- An object becomes an array of @[key, value]@ pairs sorted by key, so the
-- insertion order of the keys does not matter; an array keeps its order; a
-- scalar is returned unchanged. The walk stops after a nesting depth of @10@:
-- a value nested deeper is kept as it is.
freezeValue :: Value -> Value
freezeValue = go freezeDepth
  where
    go :: Int -> Value -> Value
    go depth value
      | depth <= 0 = value
      | otherwise =
          case value of
            Aeson.Object object ->
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.Array (Vector.fromList [Aeson.String (Key.toText key), go (depth - 1) item])
                    | (key, item) <- sortOn fst (KeyMap.toList object)
                    ]
                )
            Aeson.Array items -> Aeson.Array (Vector.map (go (depth - 1)) items)
            _ -> value

-- | The default cache key of a value, as its canonical CBOR encoding.
--
-- The value is first frozen by 'freezeValue', so the encoding is independent
-- of the insertion order of object keys; arrays keep their order. Integers
-- are encoded as CBOR integers, the other numbers as CBOR doubles; the key is
-- the encoding bytes of the frozen value.
defaultCacheKey :: Value -> CacheKey
defaultCacheKey = CacheKey . toStrictByteString . encodeFrozen . freezeValue

-- | The full key of a cache entry: the namespace paired with the cache key, whose
-- bytes are base64-encoded into the text part of the full key.
--
-- Two entries with the same namespace and the same key share a full key, and the
-- same key under different namespaces addresses different entries.
cacheFullKey :: Namespace -> CacheKey -> FullKey
cacheFullKey namespace (CacheKey bytes) =
  (namespace, decodeUtf8 (Base64.encode bytes))

-- | Look up a cache entry under its namespace and key.
--
-- The stored value is returned when the entry exists and has not expired;
-- 'Nothing' is returned when the entry is absent, has expired or the cache
-- fails, so a broken cache never fails a run.
cacheLookup :: Cache v -> Namespace -> CacheKey -> IO (Maybe v)
cacheLookup cache namespace key = do
  result <- cacheGet cache [fullKey]
  case result of
    Left _ -> pure Nothing
    Right entries -> pure (Map.lookup fullKey entries)
  where
    fullKey = cacheFullKey namespace key

-- | Store a value in the cache under its namespace and key.
--
-- The time to live of the policy is applied to the entry; a policy without a
-- time to live stores an entry that never expires. A cache failure is
-- ignored, so a broken cache never fails a run.
cacheStore :: Cache v -> Namespace -> CachePolicy -> CacheKey -> v -> IO ()
cacheStore cache namespace policy key value =
  cacheSet cache (Map.singleton fullKey (value, cacheTtl policy)) >> pure ()
  where
    fullKey = cacheFullKey namespace key

-- | The canonical CBOR encoding of a frozen value.
encodeFrozen :: Value -> Encoding
encodeFrozen value =
  case value of
    Aeson.Array items ->
      encodeListLen (fromIntegral (Vector.length items)) <> foldMap encodeFrozen items
    Aeson.Object object ->
      let pairs = sortOn fst (KeyMap.toList object)
      in encodeMapLen (fromIntegral (length pairs))
          <> foldMap (\(key, item) -> encodeString (Key.toText key) <> encodeFrozen item) pairs
    Aeson.String text -> encodeString text
    Aeson.Number _ -> numberToEncoding value
    Aeson.Bool bool -> encodeBool bool
    Aeson.Null -> encodeNull

-- | The CBOR encoding of a number value: an integer literal as a CBOR
-- integer, any other number as a CBOR double, so that @1@ and @1.0@ do not
-- share a key.
numberToEncoding :: Value -> Encoding
numberToEncoding value =
  case Aeson.fromJSON value :: Aeson.Result Integer of
    Aeson.Success integer -> encodeInteger integer
    Aeson.Error _ ->
      case Aeson.fromJSON value :: Aeson.Result Double of
        Aeson.Success double -> encodeDouble double
        Aeson.Error _ -> encodeNull
