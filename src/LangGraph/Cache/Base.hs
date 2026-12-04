-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The task cache contract: namespaces, full keys and the get, set and clear
-- operations.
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
newtype Namespace = Namespace [Text]
  deriving stock (Eq, Ord, Show)

-- | The full address of a cache entry: its namespace and a text key.
type FullKey = (Namespace, Text)

-- | A cache operation failure.
--
-- Failures are returned as values; no cache operation throws an exception
-- through the interface.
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
