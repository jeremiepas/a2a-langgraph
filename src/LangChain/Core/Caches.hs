-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The response cache of a model call.
--
-- This module ports @libs/core/langchain_core/caches.py@ of @langchain-core@
-- 1.8.6. A 'Cache' is the interface a model uses to look a response up before
-- a call and to write the generated candidates back afterwards. The
-- in-memory implementation keeps its entries in a map guarded by an 'MVar',
-- so it is safe to use from several threads. A lookup of an absent pair
-- answers 'Nothing'.
module LangChain.Core.Caches
  ( Cache (..)
  , CacheSetting (..)
  , CacheError (..)
  , newInMemoryCache
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (Exception, throwIO)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Text (Text)
import LangChain.Core.Outputs.ChatResult (GenerationValue)

-- | The response cache interface.
--
-- A cache looks a response up by a prompt text and a model-configuration
-- text, updates the generations stored for that pair and clears every entry.
-- The two key parts are the serialized prompt and the serialized invocation
-- parameters, following the Python @BaseCache@.
data Cache = Cache
  { cacheLookup :: Text -> Text -> IO (Maybe [GenerationValue])
  -- ^ Look the generations of a prompt and configuration up; 'Nothing' on a
  -- miss.
  , cacheUpdate :: Text -> Text -> [GenerationValue] -> IO ()
  -- ^ Store the generations of a prompt and configuration.
  , cacheClear :: IO ()
  -- ^ Remove every stored pair.
  }

-- | The cache setting of a model call.
--
-- A disabled setting never reads or writes a cache, the default setting uses
-- the process-wide cache when one is set, the global setting requires the
-- process-wide cache, and the custom setting uses the cache the caller
-- supplied.
data CacheSetting
  = CacheDisabled
  -- ^ Never use a cache.
  | CacheDefault
  -- ^ Use the process-wide cache when it is set.
  | CacheGlobal
  -- ^ Require the process-wide cache.
  | CacheCustom !Cache
  -- ^ Use the cache supplied by the caller.

-- | A failure of a cache operation.
--
-- The only failure is a non-positive maximum size; the constructor fails
-- before any cache state is built.
data CacheError
  = -- | The maximum size must be greater than zero.
    MaxSizeNotPositive
  deriving stock (Eq)

-- | Show the Python message of a cache failure.
instance Show CacheError where
  show MaxSizeNotPositive = "maxsize must be greater than 0"

-- | A cache failure can abort a model call.
instance Exception CacheError

-- | One stored pair and its insertion position.
data CacheEntry = CacheEntry
  { cacheEntrySequence :: !Int
  -- ^ The insertion counter of the pair; a lower value is older.
  , cacheEntryGenerations :: ![GenerationValue]
  -- ^ The generations stored for the pair.
  }

-- | The state of an in-memory cache.
data CacheState = CacheState
  { cacheStateEntries :: !(Map (Text, Text) CacheEntry)
  -- ^ The stored pairs.
  , cacheStateNext :: !Int
  -- ^ The insertion counter of the next new pair.
  }

-- | The empty cache state.
emptyCacheState :: CacheState
emptyCacheState = CacheState Map.empty 0

-- | Create an empty in-memory cache.
--
-- @Nothing@ gives an unbounded cache. A maximum of zero or less fails with
-- 'MaxSizeNotPositive', whose message is @maxsize must be greater than 0@.
-- The cache starts empty; a write of a new pair appends it, a write of an
-- existing pair replaces its value without moving it, and a write of a new
-- pair while the cache holds its maximum removes the oldest insertion first.
newInMemoryCache :: Maybe Int -> IO Cache
newInMemoryCache maximumSize = do
  case maximumSize of
    Just limit | limit <= 0 -> throwIO MaxSizeNotPositive
    _ -> pure ()
  state <- newMVar emptyCacheState
  pure
    Cache
      { cacheLookup = lookupEntry state
      , cacheUpdate = updateEntry maximumSize state
      , cacheClear = clearEntries state
      }

-- | Look a pair up in the cache state.
lookupEntry :: MVar CacheState -> Text -> Text -> IO (Maybe [GenerationValue])
lookupEntry state prompt llmString =
  withMVar state $ \current ->
    pure
      ( cacheEntryGenerations
          <$> Map.lookup (prompt, llmString) (cacheStateEntries current)
      )

-- | Store the generations of a pair in the cache state.
--
-- An existing pair keeps its insertion position and only its value changes.
-- A new pair is appended, after the oldest pair is removed when the cache
-- already holds its maximum.
updateEntry :: Maybe Int -> MVar CacheState -> Text -> Text -> [GenerationValue] -> IO ()
updateEntry maximumSize state prompt llmString generations =
  modifyMVar_ state $ \current ->
    pure $ case Map.lookup key (cacheStateEntries current) of
      Just entry ->
        current
          { cacheStateEntries =
              Map.insert
                key
                entry {cacheEntryGenerations = generations}
                (cacheStateEntries current)
          }
      Nothing ->
        let entries = cacheStateEntries current
            kept = case maximumSize of
              Just limit | Map.size entries >= limit -> removeOldest entries
              _ -> entries
            next = cacheStateNext current
         in current
              { cacheStateEntries =
                  Map.insert key (CacheEntry next generations) kept
              , cacheStateNext = next + 1
              }
  where
    key = (prompt, llmString)

-- | Remove the entry with the lowest insertion counter.
removeOldest :: Map (Text, Text) CacheEntry -> Map (Text, Text) CacheEntry
removeOldest entries =
  case Map.toList entries of
    [] -> entries
    pairs ->
      Map.delete
        (fst (minimumBy (comparing (cacheEntrySequence . snd)) pairs))
        entries

-- | Clear every pair of the cache state.
clearEntries :: MVar CacheState -> IO ()
clearEntries state = modifyMVar_ state (const (pure emptyCacheState))
