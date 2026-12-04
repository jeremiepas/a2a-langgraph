-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The in-memory store: items and vectors kept in memory, search ranking by
-- cosine similarity, and namespace listing.
module LangGraph.Store.Memory
  ( MemoryStore (..)
  , newMemoryStore
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import LangGraph.Store.Base
  ( GetOp (..)
  , IndexConfig
  , Item (..)
  , ListNamespacesOp (..)
  , MatchCondition (..)
  , MatchType (..)
  , Namespace (..)
  , Op (..)
  , PutOp (..)
  , QueryResult (..)
  , SearchItem (..)
  , SearchOp (..)
  , Store (..)
  , StoreError (..)
  , validateOp
  )
import LangGraph.Store.Filter (filterFromValue, matchesFilter)

-- | The in-memory store: the 'Store' record it exposes, the items it holds and
-- the index configuration it was created with. The items live in one
-- transaction variable and are lost when the process exits.
data MemoryStore = MemoryStore
  { -- | The blocking store interface backed by this in-memory state.
    memoryStore :: !Store
  , -- | The stored items, keyed by namespace and key.
    memoryItems :: !(TVar (Map (Namespace, Text) Item))
  , -- | The index configuration of the store, or 'Nothing' when semantic
    -- search is off.
    memoryIndex :: !(Maybe IndexConfig)
  }

-- | Create an empty in-memory store.
--
-- An index configuration enables semantic search; 'Nothing' keeps it off. A
-- store created with 'Nothing' ignores the index argument of a put and answers
-- a search like a search without a query. A new store holds no item, and its
-- items are visible only through the store that owns them.
newMemoryStore :: Maybe IndexConfig -> IO MemoryStore
newMemoryStore index = do
  items <- newTVarIO Map.empty
  pure
    MemoryStore
      { memoryStore = memoryStoreRecord items
      , memoryItems = items
      , memoryIndex = index
      }

-- | Build the store interface over the transaction variable that holds the
-- items.
memoryStoreRecord :: TVar (Map (Namespace, Text) Item) -> Store
memoryStoreRecord items =
  Store
    { storeBatch = memoryBatch items
    , storeSupportsTTL = False
    , storeTTLConfig = Nothing
    }

-- | Run a batch in order.
--
-- Every operation is checked with 'validateOp' and every put with an explicit
-- time to live is refused before any operation executes, so a batch that holds
-- one invalid operation changes nothing. A successful batch returns one result
-- per operation at the same position.
memoryBatch ::
  TVar (Map (Namespace, Text) Item) ->
  [Op] ->
  IO (Either StoreError [QueryResult])
memoryBatch items ops =
  case mapM_ validateOp ops >> mapM_ validatePutTTL ops >> mapM_ validateSearchFilter ops of
    Left failure -> pure (Left failure)
    Right () -> Right <$> traverse (runMemoryOp items) ops

-- | Check the filter of a search before any operation executes, so a malformed
-- filter fails the batch with the filter error.
validateSearchFilter :: Op -> Either StoreError ()
validateSearchFilter (OpSearch op) =
  case searchFilter op of
    Nothing -> Right ()
    Just value -> () <$ filterFromValue value
validateSearchFilter _ = Right ()

-- | Refuse an explicit time to live because the in-memory store does not
-- support one.
validatePutTTL :: Op -> Either StoreError ()
validatePutTTL (OpPut op)
  | Just _ <- putTTL op =
      Left (StoreTTLError "the in-memory store does not support a time to live")
validatePutTTL _ = Right ()

-- | Execute one operation against the item map.
runMemoryOp ::
  TVar (Map (Namespace, Text) Item) ->
  Op ->
  IO QueryResult
runMemoryOp items = \case
  OpGet op -> do
    current <- readTVarIO items
    pure (ResultItem (Map.lookup (getNamespace op, getKey op) current))
  OpSearch op -> do
    current <- readTVarIO items
    pure (ResultItems (searchItems op current))
  OpPut op -> do
    case putValue op of
      Nothing -> do
        atomically $
          modifyTVar' items (Map.delete (putNamespace op, putKey op))
        pure (ResultItems [])
      Just value -> do
        now <- getCurrentTime
        atomically $
          modifyTVar'
            items
            ( Map.alter
                (Just . storeItem now value)
                (putNamespace op, putKey op)
            )
        pure (ResultItems [])
    where
      storeItem now value maybeItem =
        case maybeItem of
          Nothing ->
            Item
              { itemNamespace = putNamespace op
              , itemKey = putKey op
              , itemValue = value
              , itemCreatedAt = now
              , itemUpdatedAt = now
              }
          Just item ->
            item
              { itemValue = value
              , itemUpdatedAt = now
              }
  OpListNamespaces op -> do
    current <- readTVarIO items
    pure (ResultNamespaces (listNamespaces op current))

-- | Search the items whose namespace starts with the search prefix.
--
-- The prefix compares whole labels and an empty prefix keeps every item. The
-- filter keeps the matching items, the first offset is skipped and at most the
-- limit is returned. The items follow the namespace-then-key order of the item
-- map, so the order is stable and concatenating pages reproduces the full
-- listing. A result of a search without a query carries no score.
searchItems ::
  SearchOp ->
  Map (Namespace, Text) Item ->
  [SearchItem]
searchItems op current =
  take (max 0 (searchLimit op))
    . drop (max 0 (searchOffset op))
    . map toSearchItem
    . filter matches
    $ [ item
      | ((namespace, _), item) <- Map.toAscList current
      , namespaceHasPrefix (searchNamespace op) namespace
      ]
  where
    matches item = case searchFilter op of
      Nothing -> True
      Just value -> case filterFromValue value of
        Right filterValue -> matchesFilter filterValue (itemValue item)
        Left _ -> False

-- | Whether a namespace starts with a prefix, comparing whole labels.
namespaceHasPrefix :: Namespace -> Namespace -> Bool
namespaceHasPrefix (Namespace prefix) (Namespace labels) =
  prefix `isPrefixOf` labels

-- | Turn a stored item into a scoreless search result.
toSearchItem :: Item -> SearchItem
toSearchItem item =
  SearchItem
    { searchItemNamespace = itemNamespace item
    , searchItemKey = itemKey item
    , searchItemValue = itemValue item
    , searchItemCreatedAt = itemCreatedAt item
    , searchItemUpdatedAt = itemUpdatedAt item
    , searchItemScore = Nothing
    }

-- | List the namespaces that hold at least one item.
--
-- A namespace must satisfy every prefix and suffix condition, comparing whole
-- labels, where @*@ matches exactly one label. A maximum depth truncates every
-- result to that many labels and removes the duplicates; without one the full
-- paths are kept. The namespaces are sorted, the first offset is skipped and at
-- most the limit is returned. An empty store gives an empty list.
listNamespaces ::
  ListNamespacesOp ->
  Map (Namespace, Text) Item ->
  [Namespace]
listNamespaces op current =
  take (max 0 (listLimit op))
    . drop (max 0 (listOffset op))
    . Set.toList
    . Set.fromList
    . map truncateNamespace
    . filter matchesConditions
    $ [namespace | ((namespace, _), _) <- Map.toList current]
  where
    matchesConditions namespace =
      all (`matchesNamespace` namespace) (listConditions op)
    truncateNamespace (Namespace labels) =
      case listMaxDepth op of
        Nothing -> Namespace labels
        Just depth -> Namespace (take (max 0 depth) labels)

-- | Whether a namespace satisfies a listing condition, comparing whole labels.
--
-- A prefix compares from the start of the namespace, a suffix from its end, and
-- @*@ matches exactly one label in either direction. A namespace shorter than
-- the pattern cannot satisfy it.
matchesNamespace :: MatchCondition -> Namespace -> Bool
matchesNamespace condition (Namespace labels) =
  case matchType condition of
    MatchPrefix -> matchesPath (matchPath condition) labels
    MatchSuffix ->
      matchesPath (matchPath condition) (drop (length labels - length pattern) labels)
  where
    pattern = matchPath condition

-- | Whether the labels of a namespace match a pattern label by label.
matchesPath :: [Text] -> [Text] -> Bool
matchesPath pattern labels =
  length labels >= length pattern
    && and (zipWith matchesLabel pattern labels)
  where
    matchesLabel patternLabel label = patternLabel == "*" || patternLabel == label
