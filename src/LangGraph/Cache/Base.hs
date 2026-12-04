-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The task cache contract: namespaces, full keys and the get, set and clear
-- operations.
--
-- A key is a namespace, a list of text segments, paired with a text key.
-- Writing takes an optional time to live in seconds; 'Nothing' never expires.
-- Reading a list of keys returns only the entries that exist and have not
-- expired, keyed by their full key, and an empty key list returns an empty map.
-- Clearing 'Nothing' removes every entry, while a list of namespaces removes
-- only those namespaces.
--
-- Failures are returned as values rather than thrown: 'CacheBackendError'
-- reports a storage failure and 'CacheDecodeError' carries the full key and the
-- serializer error of a stored value that cannot be decoded.
module LangGraph.Cache.Base
  ( Namespace (..)
  , FullKey
  , CacheError (..)
  , Cache (..)
  ) where

import Data.Map (Map)
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Base (SerdeError)

-- | The namespace a cache entry lives under: a list of text segments.
--
-- Two entries with the same text key but different namespaces are distinct, so
-- clearing one namespace leaves the other in place.
newtype Namespace = Namespace [Text]
  deriving stock (Eq, Ord, Show)

-- | The full address of a cache entry: its namespace and a text key.
--
-- The namespace is the first component and the text key is the second.
type FullKey = (Namespace, Text)

-- | A cache operation failure.
--
-- Failures are returned as values; no cache operation throws an exception
-- through the interface. A stored value that cannot be decoded, including a
-- type the serializer's allowlist blocks, is reported with the full key and
-- the serializer error instead of being treated as an absent key.
data CacheError
  = -- | The storage backend failed.
    CacheBackendError !Text
  | -- | A stored value could not be decoded by the serializer.
    CacheDecodeError !FullKey !SerdeError
  deriving stock (Eq, Show)

-- | The cache contract: read, write and clear entries keyed by a 'FullKey'.
--
-- A stored value is serialized when it is written and decoded when it is read.
data Cache v = Cache
  { -- | Read the entries for the given full keys, omitting absent and expired
    -- entries.
    cacheGet :: [FullKey] -> IO (Either CacheError (Map FullKey v))
  , -- | Write each entry with an optional time to live in seconds; 'Nothing'
    -- means the entry never expires.
    cacheSet :: Map FullKey (v, Maybe Int) -> IO (Either CacheError ())
  , -- | Clear every entry when given 'Nothing', or only the named namespaces
    -- when given a list.
    cacheClear :: Maybe [Namespace] -> IO (Either CacheError ())
  }
