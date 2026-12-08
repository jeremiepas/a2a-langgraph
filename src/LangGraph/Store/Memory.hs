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
import Data.Aeson (Value)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import LangGraph.Store.Base
  ( GetOp (..)
  , IndexConfig (..)
  , IndexSpec (..)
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
import LangGraph.Store.Base.Embed (cosineSimilarity, ensureEmbeddings, extractTexts)
import LangGraph.Store.Filter (filterFromValue, matchesFilter)

-- | The in-memory store: the t'Store' record it exposes, the items and the
-- vectors it holds and the index configuration it was created with. The items
-- and vectors live in transaction variables and are lost when the process
-- exits.
data MemoryStore = MemoryStore
  { -- | The blocking store interface backed by this in-memory state.
    memoryStore :: !Store
  , -- | The stored items, keyed by namespace and key.
    memoryItems :: !(TVar (Map (Namespace, Text) Item))
  , -- | The index configuration of the store, or 'Nothing' when semantic
    -- search is off.
    memoryIndex :: !(Maybe IndexConfig)
  , -- | The embedding vectors of the indexed items, keyed by namespace and key.
    -- Each item keeps one vector per indexed text, and an item put with the
    -- index disabled keeps none.
    memoryVectors :: !(TVar (Map (Namespace, Text) [[Double]]))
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
  vectors <- newTVarIO Map.empty
  pure
    MemoryStore
      { memoryStore = memoryStoreRecord items vectors index
      , memoryItems = items
      , memoryIndex = index
      , memoryVectors = vectors
      }

-- | Build the store interface over the transaction variables that hold the
-- items and the vectors.
memoryStoreRecord ::
  TVar (Map (Namespace, Text) Item) ->
  TVar (Map (Namespace, Text) [[Double]]) ->
  Maybe IndexConfig ->
  Store
memoryStoreRecord items vectors index =
  Store
    { storeBatch = memoryBatch items vectors index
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
  TVar (Map (Namespace, Text) [[Double]]) ->
  Maybe IndexConfig ->
  [Op] ->
  IO (Either StoreError [QueryResult])
memoryBatch items vectors index ops =
  case mapM_ validateOp ops >> mapM_ validatePutTTL ops >> mapM_ validateSearchFilter ops of
    Left failure -> pure (Left failure)
    Right () -> go ops
  where
    go [] = pure (Right [])
    go (op : restOps) = do
      result <- runMemoryOp items vectors index op
      case result of
        Left failure -> pure (Left failure)
        Right queryResult -> do
          rest <- go restOps
          pure (fmap (queryResult :) rest)

-- | Check the filter of a search before any operation executes, so a malformed
-- filter fails the batch with the filter error.
validateSearchFilter :: Op -> Either StoreError ()
validateSearchFilter (OpSearch op) =
  case searchFilter op of
    Nothing -> Right ()
    Just value -> () <$ filterFromValue value
validateSearchFilter _ = Right ()

-- | Refuse an explicit positive time to live because the in-memory store does
-- not support one. @Just Nothing@ asks for no expiry, which the store accepts.
validatePutTTL :: Op -> Either StoreError ()
validatePutTTL (OpPut op)
  | Just (Just _) <- putTTL op =
      Left (StoreTTLError "the in-memory store does not support a time to live")
validatePutTTL _ = Right ()

-- | Execute one operation against the item and vector maps.
runMemoryOp ::
  TVar (Map (Namespace, Text) Item) ->
  TVar (Map (Namespace, Text) [[Double]]) ->
  Maybe IndexConfig ->
  Op ->
  IO (Either StoreError QueryResult)
runMemoryOp items vectorsVar index = \case
  OpGet op -> do
    current <- readTVarIO items
    pure (Right (ResultItem (Map.lookup (getNamespace op, getKey op) current)))
  OpSearch op -> do
    current <- readTVarIO items
    vectors <- readTVarIO vectorsVar
    results <- searchResults index op current vectors
    pure $ case results of
      Left failure -> Left failure
      Right searchItems -> Right (ResultItems searchItems)
  OpPut op ->
    case putValue op of
      Nothing -> do
        let key = (putNamespace op, putKey op)
        atomically $ do
          modifyTVar' items (Map.delete key)
          modifyTVar' vectorsVar (Map.delete key)
        pure (Right (ResultItems []))
      Just value -> do
        now <- getCurrentTime
        newVectors <- indexVectorFor index (putIndex op) value
        case newVectors of
          Left failure -> pure (Left failure)
          Right vectorsForItem -> do
            let key = (putNamespace op, putKey op)
            atomically $ do
              modifyTVar'
                items
                (Map.alter (Just . makeItem now (putNamespace op) (putKey op) value) key)
              modifyTVar' vectorsVar (Map.insert key vectorsForItem)
            pure (Right (ResultItems []))
  OpListNamespaces op -> do
    current <- readTVarIO items
    pure (Right (ResultNamespaces (listNamespaces op current)))

-- | Build the item a put stores, keeping the creation time of a replaced item.
makeItem :: UTCTime -> Namespace -> Text -> Value -> Maybe Item -> Item
makeItem now namespace key value maybeItem =
  case maybeItem of
    Nothing ->
      Item
        { itemNamespace = namespace
        , itemKey = key
        , itemValue = value
        , itemCreatedAt = now
        , itemUpdatedAt = now
        }
    Just item ->
      item
        { itemValue = value
        , itemUpdatedAt = now
        }

-- | The field paths a put indexes, or 'Nothing' when it stores no vector.
--
-- A disabled index stores nothing. With the default index the fields come from
-- the store configuration, and an explicit field list replaces them; both are
-- ignored when the store has no index configuration.
indexFieldsFor :: IndexSpec -> Maybe IndexConfig -> Maybe [Text]
indexFieldsFor IndexDisabled _ = Nothing
indexFieldsFor IndexDefault config = fmap indexFields config
indexFieldsFor (IndexFields fields) (Just _) = Just fields
indexFieldsFor (IndexFields _) Nothing = Nothing

-- | Embed the texts a put selects and return one vector per text, or an
-- embedding error when the function returns a different number of vectors.
indexVectorFor ::
  Maybe IndexConfig ->
  IndexSpec ->
  Value ->
  IO (Either StoreError [[Double]])
indexVectorFor config indexSpec value =
  case (indexFieldsFor indexSpec config, config) of
    (Just fields, Just indexConfig) ->
      ensureEmbeddings (indexEmbed indexConfig) (extractTexts fields value)
    _ -> pure (Right [])

-- | Search the items whose namespace starts with the search prefix.
--
-- The prefix compares whole labels and an empty prefix keeps every item. The
-- filter keeps the matching items. With an index and a non-empty query the
-- items are ranked by their best cosine score, then the first offset is skipped
-- and at most the limit is returned; an item without a vector follows the
-- scored items without a score. A search without a query keeps the stable
-- namespace-then-key order and sets no score.
searchResults ::
  Maybe IndexConfig ->
  SearchOp ->
  Map (Namespace, Text) Item ->
  Map (Namespace, Text) [[Double]] ->
  IO (Either StoreError [SearchItem])
searchResults index op current vectors = do
  queryEmbed <- embedQuery
  case queryEmbed of
    Left failure -> pure (Left failure)
    Right maybeQuery ->
      let candidates =
            map toSearchItem
              . filter matches
              $ [ item
                | ((namespace, _), item) <- Map.toAscList current
                , namespaceHasPrefix (searchNamespace op) namespace
                ]
       in pure
            ( Right
                ( take (max 0 (searchLimit op))
                    . drop (max 0 (searchOffset op))
                    . rank maybeQuery vectors
                    $ candidates
                )
            )
  where
    matches item = case searchFilter op of
      Nothing -> True
      Just value -> case filterFromValue value of
        Right filterValue -> matchesFilter filterValue (itemValue item)
        Left _ -> False

    embedQuery :: IO (Either StoreError (Maybe [Double]))
    embedQuery = case searchQuery op of
      Just text
        | not (Text.null text)
        , Just indexConfig <- index -> do
            result <- ensureEmbeddings (indexEmbed indexConfig) [text]
            pure $ case result of
              Left failure -> Left failure
              Right (vector : _) -> Right (Just vector)
              Right [] ->
                Left
                  ( StoreEmbeddingError
                      "the embedding function returned no vector for the query"
                  )
      _ -> pure (Right Nothing)

-- | Assign each item its best cosine score and sort the scored items first.
--
-- The best score of an item is the largest similarity between the query and any
-- of its vectors. The scored items are sorted by descending score and the items
-- without a vector follow them without a score; the sort is stable, so items of
-- equal score keep their namespace-then-key order. A search without a query
-- leaves every item without a score.
rank ::
  Maybe [Double] ->
  Map (Namespace, Text) [[Double]] ->
  [SearchItem] ->
  [SearchItem]
rank Nothing _ items = items
rank (Just query) vectors items =
  sortOn sortKey
    [ item {searchItemScore = bestScore item}
    | item <- items
    ]
  where
    bestScore item =
      case Map.lookup (searchItemNamespace item, searchItemKey item) vectors of
        Just vectorsForItem ->
          case map (cosineSimilarity query) vectorsForItem of
            [] -> Nothing
            scores -> Just (maximum scores)
        Nothing -> Nothing
    sortKey item =
      case searchItemScore item of
        Just score -> (0 :: Int, negate score)
        Nothing -> (1 :: Int, 0 :: Double)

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
