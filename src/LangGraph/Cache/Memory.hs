-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The in-memory task cache, with namespaces and time to live.
--
-- Entries live in one transaction variable, so a read, write or clear is safe
-- to use from several threads. A value is serialized when it is written and
-- decoded when it is read; a read that finds an expired entry removes it from
-- the store, while an entry written with no time to live remains indefinitely.
-- Reading an empty list of keys returns an empty map. A stored payload that
-- does not decode, or a type the serializer refuses, fails the read with a
-- 'CacheDecodeError' carrying the full key and the serializer error.
module LangGraph.Cache.Memory
  ( -- * In-memory cache
    newInMemoryCache
  ) where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , writeTVar
  )
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import LangGraph.Cache.Base
  ( Cache (..)
  , CacheError (..)
  , FullKey
  , Namespace
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeConfig
  , SerdeType
  , TypedValue
  , dumpsTyped
  , loadsTyped
  )

-- | The stored entries, keyed by namespace and then by text key.
--
-- An entry carries its serialized value and its expiry instant; 'Nothing'
-- means the entry never expires.
type MemoryStore = Map Namespace (Map Text (TypedValue, Maybe UTCTime))

-- | Create an empty in-memory cache that serializes with the given
-- configuration.
--
-- Each write is encoded with 'dumpsTyped' and each read is decoded with
-- 'loadsTyped'. A time to live of @n@ seconds expires the entry @n@ seconds
-- after the write; no time to live keeps the entry forever. An expired entry is
-- removed from the store when a read finds it.
newInMemoryCache :: SerdeType v => SerdeConfig -> IO (Cache v)
newInMemoryCache serde = do
  store <- newTVarIO Map.empty
  pure
    Cache
      { cacheGet = getEntries serde store
      , cacheSet = setEntries store
      , cacheClear = clearEntries store
      }

-- | Read the live entries among the requested keys.
--
-- The read removes every requested entry whose expiry has passed, and reports
-- a stored value that does not decode, or a stored type the serializer refuses,
-- as a 'CacheDecodeError' naming the full key and the serializer error.
getEntries
  :: SerdeType v
  => SerdeConfig
  -> TVar MemoryStore
  -> [FullKey]
  -> IO (Either CacheError (Map FullKey v))
getEntries serde store keys = do
  now <- getCurrentTime
  atomically $ do
    entries <- readTVar store
    let (updated, result, failure) =
          List.foldl' (lookupEntry now serde) (entries, Map.empty, Nothing) keys
    writeTVar store updated
    pure (maybe (Right result) Left failure)

-- | Look one key up against the current store.
--
-- An absent key is omitted, an expired key is deleted, and a payload that
-- does not decode is recorded as the first failure.
lookupEntry
  :: SerdeType v
  => UTCTime
  -> SerdeConfig
  -> (MemoryStore, Map FullKey v, Maybe CacheError)
  -> FullKey
  -> (MemoryStore, Map FullKey v, Maybe CacheError)
lookupEntry now serde (current, result, failure) fullKey@(namespace, name) =
  case Map.lookup namespace current >>= Map.lookup name of
    Nothing -> (current, result, failure)
    Just (typed, expiry)
      | hasExpired now expiry ->
          (Map.adjust (Map.delete name) namespace current, result, failure)
      | otherwise ->
          case loadsTyped serde typed of
            Left serdeError ->
              (current, result, firstFailure failure (CacheDecodeError fullKey serdeError))
            Right value ->
              (current, Map.insert fullKey value result, failure)

-- | Whether an entry expiry has passed.
hasExpired :: UTCTime -> Maybe UTCTime -> Bool
hasExpired now = \case
  Nothing -> False
  Just expiry -> expiry <= now

-- | Keep the first failure of a read, if it already has one.
firstFailure :: Maybe CacheError -> CacheError -> Maybe CacheError
firstFailure failure newFailure =
  case failure of
    Just existing -> Just existing
    Nothing -> Just newFailure

-- | Serialize and store each entry, giving it its expiry instant.
setEntries
  :: SerdeType v
  => TVar MemoryStore
  -> Map FullKey (v, Maybe Int)
  -> IO (Either CacheError ())
setEntries store entries = do
  now <- getCurrentTime
  let stored = Map.map (storeEntry now) entries
  atomically $ modifyTVar' store (insertEntries stored)
  pure (Right ())

-- | Serialize one value and compute its expiry instant from its time to live.
--
-- The value is serialized as the entry is written, so the stored entry is a
-- snapshot that does not change when the caller changes its own value.
storeEntry :: SerdeType v => UTCTime -> (v, Maybe Int) -> (TypedValue, Maybe UTCTime)
storeEntry now (value, timeToLive) =
  let typed = dumpsTyped value
   in typed
        `seq` ( typed
              , fmap (\seconds -> addUTCTime (fromIntegral seconds) now) timeToLive
              )

-- | Insert every serialized entry into the store.
insertEntries :: Map FullKey (TypedValue, Maybe UTCTime) -> MemoryStore -> MemoryStore
insertEntries entries initial = List.foldl' insertOne initial (Map.toList entries)
  where
    insertOne current ((namespace, name), stored) =
      Map.alter (Just . Map.insert name stored . fromMaybe Map.empty) namespace current

-- | Clear every entry, or only the named namespaces.
clearEntries :: TVar MemoryStore -> Maybe [Namespace] -> IO (Either CacheError ())
clearEntries store namespaces = do
  atomically $
    case namespaces of
      Nothing -> writeTVar store Map.empty
      Just only -> modifyTVar' store (\entries -> List.foldl' (flip Map.delete) entries only)
  pure (Right ())
