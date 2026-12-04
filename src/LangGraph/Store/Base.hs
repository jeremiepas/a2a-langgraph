-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The store interface: an item, a search result, the four operations,
-- time-to-live and index configuration, and the namespace rules.
module LangGraph.Store.Base
  ( Namespace (..)
  , StoreError (..)
  , Item (..)
  , SearchItem (..)
  , IndexSpec (..)
  , TTLConfig (..)
  , IndexConfig (..)
  , MatchType (..)
  , MatchCondition (..)
  , Op (..)
  , GetOp (..)
  , SearchOp (..)
  , PutOp (..)
  , ListNamespacesOp (..)
  , QueryResult (..)
  , Store (..)
  , SearchQuery (..)
  , NamespacesQuery (..)
  , defaultGetOp
  , defaultSearchOp
  , defaultPutOp
  , defaultListNamespacesOp
  , defaultSearchQuery
  , defaultNamespacesQuery
  , storeGet
  , storeSearch
  , storePut
  , storeDelete
  , storeListNamespaces
  , validateLabels
  , validatePutTarget
  , validateOp
  ) where

import Data.Aeson (Value (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)

-- | A path of labels that addresses a place in a store.
--
-- The empty namespace is the root: a search, a listing, a get and a delete may
-- all be addressed with it, while a put names a non-empty place. A label is a
-- non-empty text with no period and no NUL character; a listing pattern may use
-- @*@ to match exactly one label.
newtype Namespace = Namespace {unNamespace :: [Text]}
  deriving stock (Eq, Ord, Show)

-- | A failure of a store operation.
data StoreError
  = -- | The namespace violates the namespace rules.
    StoreNamespaceError Text
  | -- | The filter is malformed or uses an unknown operator.
    StoreFilterError Text
  | -- | The embedding function returned an unexpected number of vectors.
    StoreEmbeddingError Text
  | -- | The store does not support the requested time-to-live.
    StoreTTLError Text
  | -- | The storage backend failed.
    StoreBackendError Text
  deriving stock (Eq, Show)

-- | A stored item: the namespace that holds it, its key inside that namespace, a
-- JSON object value, and the times it was created and last updated.
data Item = Item
  { -- | The namespace path that holds the item.
    itemNamespace :: !Namespace
  , -- | The key that identifies the item inside its namespace.
    itemKey :: !Text
  , -- | The stored JSON object.
    itemValue :: !Value
  , -- | The time the item was created.
    itemCreatedAt :: !UTCTime
  , -- | The time the item was last updated.
    itemUpdatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

-- | A search result: the five fields of an item and an optional similarity
-- score. The score is 'Nothing' for a result produced without a query.
data SearchItem = SearchItem
  { -- | The namespace path that holds the item.
    searchItemNamespace :: !Namespace
  , -- | The key that identifies the item inside its namespace.
    searchItemKey :: !Text
  , -- | The stored JSON object.
    searchItemValue :: !Value
  , -- | The time the item was created.
    searchItemCreatedAt :: !UTCTime
  , -- | The time the item was last updated.
    searchItemUpdatedAt :: !UTCTime
  , -- | The similarity score, or 'Nothing' when the result was not ranked.
    searchItemScore :: !(Maybe Double)
  }
  deriving stock (Eq, Show)

-- | The index argument of a put: use the configured fields, disable indexing,
-- or index a field list given for this put.
data IndexSpec
  = -- | Use the fields of the store's index configuration.
    IndexDefault
  | -- | Store no vector for this item.
    IndexDisabled
  | -- | Index the given field paths instead of the configured ones.
    IndexFields [Text]
  deriving stock (Eq, Show)

-- | The time-to-live behaviour of a store.
data TTLConfig = TTLConfig
  { -- | Whether a read or a search refreshes the expiry of its results.
    refreshOnRead :: !Bool
  , -- | Whether expired items are omitted before a sweep deletes them.
    omitExpired :: !Bool
  , -- | The default time to live in minutes, or 'Nothing' for no expiry.
    defaultTTL :: !(Maybe Double)
  , -- | The interval of the background sweeper in minutes. 'Nothing' uses the
    -- default of five minutes; a store with no TTL configuration has no
    -- sweeper.
    sweepIntervalMinutes :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

-- | The configuration of a store's semantic index: the dimensions of its
-- vectors, the function that embeds texts and the field paths it indexes.
data IndexConfig = IndexConfig
  { -- | The number of dimensions of an embedding vector.
    indexDims :: !Int
  , -- | The function that turns a list of texts into their vectors.
    indexEmbed :: [Text] -> IO [[Double]]
  , -- | The field paths to index; the default field is @$@, the whole value.
    indexFields :: ![Text]
  }

-- | How a namespace pattern matches: from the start or from the end.
data MatchType
  = -- | Match from the start of the namespace.
    MatchPrefix
  | -- | Match from the end of the namespace.
    MatchSuffix
  deriving stock (Eq, Show)

-- | A namespace pattern for a listing and the direction it matches in. A label
-- @*@ matches exactly one label.
data MatchCondition = MatchCondition
  { -- | Whether the pattern matches a prefix or a suffix.
    matchType :: !MatchType
  , -- | The labels of the pattern.
    matchPath :: ![Text]
  }
  deriving stock (Eq, Show)

-- | One operation of a batch: a get, a search, a put or a namespace listing.
data Op
  = -- | Retrieve one item.
    OpGet GetOp
  | -- | Search a namespace prefix.
    OpSearch SearchOp
  | -- | Store, replace or delete one item.
    OpPut PutOp
  | -- | List the namespaces that hold at least one item.
    OpListNamespaces ListNamespacesOp
  deriving stock (Eq, Show)

-- | Retrieve the item at a namespace and key. The refresh flag asks the store
-- to move the item's expiry, and is on by default like the Python operation.
data GetOp = GetOp
  { -- | The namespace that holds the item.
    getNamespace :: !Namespace
  , -- | The key that identifies the item inside its namespace.
    getKey :: !Text
  , -- | Whether a read of an item with a time-to-live refreshes its expiry.
    getRefreshTTL :: !Bool
  }
  deriving stock (Eq, Show)

-- | Search a namespace prefix with an optional filter, query, pagination and
-- TTL refresh. The Python defaults are a limit of 10, an offset of 0 and a
-- refresh that is on.
data SearchOp = SearchOp
  { -- | The namespace prefix to search; the empty prefix matches everything.
    searchNamespace :: !Namespace
  , -- | The JSON filter to apply, or 'Nothing' to keep every item.
    searchFilter :: !(Maybe Value)
  , -- | The maximum number of results to return; the default is 10.
    searchLimit :: !Int
  , -- | The number of matching items to skip; the default is 0.
    searchOffset :: !Int
  , -- | The natural-language query, or 'Nothing' for a plain search.
    searchQuery :: !(Maybe Text)
  , -- | Whether a search result with a time-to-live refreshes its expiry.
    searchRefreshTTL :: !Bool
  }
  deriving stock (Eq, Show)

-- | Store, replace or delete an item. A 'putValue' of 'Nothing' deletes the
-- item. The time to live has three states, like the Python @ttl@ argument:
-- 'Nothing' uses the store default, @Just Nothing@ stores no expiry and
-- @Just (Just minutes)@ stores that many minutes.
data PutOp = PutOp
  { -- | The namespace that will hold the item.
    putNamespace :: !Namespace
  , -- | The key that identifies the item inside its namespace.
    putKey :: !Text
  , -- | The value to store, or 'Nothing' to delete the item.
    putValue :: !(Maybe Value)
  , -- | How the item's value is indexed for semantic search.
    putIndex :: !IndexSpec
  , -- | The time to live in minutes, in its three-state form.
    putTTL :: !(Maybe (Maybe Double))
  }
  deriving stock (Eq, Show)

-- | List the namespaces that hold at least one item. A condition matches a
-- prefix or a suffix on whole labels, where @*@ matches exactly one label; the
-- Python defaults are a limit of 100 and an offset of 0.
data ListNamespacesOp = ListNamespacesOp
  { -- | The prefix and suffix conditions the namespaces must satisfy.
    listConditions :: ![MatchCondition]
  , -- | The maximum number of labels to keep in each result, or 'Nothing' for
    -- the full namespace.
    listMaxDepth :: !(Maybe Int)
  , -- | The maximum number of namespaces to return; the default is 100.
    listLimit :: !Int
  , -- | The number of sorted namespaces to skip; the default is 0.
    listOffset :: !Int
  }
  deriving stock (Eq, Show)

-- | The result of one operation: a get gives an optional item, a search gives
-- search items and a put gives an empty search-item list; a namespace listing
-- gives namespaces.
data QueryResult
  = -- | The item a get found, or 'Nothing' when no item is stored there.
    ResultItem !(Maybe Item)
  | -- | The results of a search; a put returns the empty list.
    ResultItems ![SearchItem]
  | -- | The namespaces a listing found.
    ResultNamespaces ![Namespace]
  deriving stock (Eq, Show)

-- | The blocking 'IO' interface every store implements.
--
-- Each operation returns its result in 'Either', so a namespace, filter,
-- embedding, time-to-live or backend failure is a value rather than an
-- exception. A batch returns one result per operation, at the same position:
-- a get gives a 'ResultItem', a search gives 'ResultItems', a put gives
-- 'ResultItems' with no item and a listing gives 'ResultNamespaces'.
data Store = Store
  { -- | Execute a list of operations in one batch and return one result for
    -- each, in the order the operations were given. Every operation is checked
    -- with 'validateOp' before any of them executes, so one invalid operation
    -- rejects the whole batch.
    storeBatch :: [Op] -> IO (Either StoreError [QueryResult])
  , -- | Whether the store accepts an explicit time to live.
    storeSupportsTTL :: !Bool
  , -- | The time-to-live configuration of the store, or 'Nothing' when the
    -- store has no time-to-live behaviour.
    storeTTLConfig :: !(Maybe TTLConfig)
  }

-- | The optional arguments of a search: the filter, the natural-language
-- query, the pagination and the refresh of the returned items.
--
-- A 'queryRefresh' of 'Nothing' takes the default of the store's time-to-live
-- configuration, which is to refresh when the configuration asks for it.
data SearchQuery = SearchQuery
  { -- | The JSON filter to apply, or 'Nothing' to keep every item.
    queryFilter :: !(Maybe Value)
  , -- | The natural-language query, or 'Nothing' for a plain search.
    queryText :: !(Maybe Text)
  , -- | The maximum number of results to return; the default is 10.
    queryLimit :: !Int
  , -- | The number of matching items to skip; the default is 0.
    queryOffset :: !Int
  , -- | Whether a returned item with a time-to-live refreshes its expiry, or
    -- 'Nothing' to use the store's default.
    queryRefresh :: !(Maybe Bool)
  }
  deriving stock (Eq, Show)

-- | The arguments of a namespace listing: the prefix and suffix conditions,
-- the maximum depth and the pagination.
data NamespacesQuery = NamespacesQuery
  { -- | The labels every listed namespace must start with, or 'Nothing' for
    -- no prefix condition.
    namespacesPrefix :: !(Maybe [Text])
  , -- | The labels every listed namespace must end with, or 'Nothing' for no
    -- suffix condition.
    namespacesSuffix :: !(Maybe [Text])
  , -- | The maximum number of labels to keep in each result, or 'Nothing' for
    -- the full namespace.
    namespacesDepth :: !(Maybe Int)
  , -- | The maximum number of namespaces to return; the default is 100.
    namespacesLimit :: !Int
  , -- | The number of sorted namespaces to skip; the default is 0.
    namespacesOffset :: !Int
  }
  deriving stock (Eq, Show)

-- | A get operation with the Python defaults: it refreshes the expiry of the
-- returned item.
defaultGetOp :: Namespace -> Text -> GetOp
defaultGetOp namespace key =
  GetOp
    { getNamespace = namespace
    , getKey = key
    , getRefreshTTL = True
    }

-- | A search operation with the Python defaults: no filter, no query, a limit
-- of 10, an offset of 0 and a refresh that is on.
defaultSearchOp :: Namespace -> SearchOp
defaultSearchOp namespace =
  SearchOp
    { searchNamespace = namespace
    , searchFilter = Nothing
    , searchLimit = 10
    , searchOffset = 0
    , searchQuery = Nothing
    , searchRefreshTTL = True
    }

-- | A put operation with the Python defaults: the store's index fields, no
-- explicit time to live and a value that is stored rather than a deletion.
defaultPutOp :: Namespace -> Text -> Value -> PutOp
defaultPutOp namespace key value =
  PutOp
    { putNamespace = namespace
    , putKey = key
    , putValue = Just value
    , putIndex = IndexDefault
    , putTTL = Nothing
    }

-- | A namespace listing with the Python defaults: no conditions, no maximum
-- depth, a limit of 100 and an offset of 0.
defaultListNamespacesOp :: ListNamespacesOp
defaultListNamespacesOp =
  ListNamespacesOp
    { listConditions = []
    , listMaxDepth = Nothing
    , listLimit = 100
    , listOffset = 0
    }

-- | A search query with the Python defaults: no filter, no query, a limit of
-- 10, an offset of 0 and a refresh taken from the store's configuration.
defaultSearchQuery :: SearchQuery
defaultSearchQuery =
  SearchQuery
    { queryFilter = Nothing
    , queryText = Nothing
    , queryLimit = 10
    , queryOffset = 0
    , queryRefresh = Nothing
    }

-- | A namespace listing with the Python defaults: no prefix or suffix, no
-- maximum depth, a limit of 100 and an offset of 0.
defaultNamespacesQuery :: NamespacesQuery
defaultNamespacesQuery =
  NamespacesQuery
    { namespacesPrefix = Nothing
    , namespacesSuffix = Nothing
    , namespacesDepth = Nothing
    , namespacesLimit = 100
    , namespacesOffset = 0
    }

-- | Retrieve the item at a namespace and key, or 'Nothing' when no item is
-- stored there.
--
-- The optional refresh flag selects whether a returned item with a
-- time-to-live refreshes its expiry; 'Nothing' takes the store's default.
storeGet ::
  Store ->
  Namespace ->
  Text ->
  Maybe Bool ->
  IO (Either StoreError (Maybe Item))
storeGet store namespace key refresh =
  runOne store (OpGet (GetOp namespace key (effectiveRefresh store refresh))) $ \case
    ResultItem found -> Right found
    other -> Left (unexpectedResult "get" other)

-- | Search a namespace prefix with the filter, query and pagination of a
-- search query.
storeSearch ::
  Store ->
  Namespace ->
  SearchQuery ->
  IO (Either StoreError [SearchItem])
storeSearch store namespace query =
  runOne store (OpSearch searchOp) $ \case
    ResultItems found -> Right found
    other -> Left (unexpectedResult "search" other)
  where
    searchOp =
      (defaultSearchOp namespace)
        { searchFilter = queryFilter query
        , searchLimit = queryLimit query
        , searchOffset = queryOffset query
        , searchQuery = queryText query
        , searchRefreshTTL = effectiveRefresh store (queryRefresh query)
        }

-- | Store, replace or delete the item at a namespace and key.
--
-- A value is always stored; use 'storeDelete' to remove an item. The index
-- argument selects the fields to index and the time-to-live argument keeps the
-- three Python states: 'Nothing' uses the store default, @Just Nothing@ stores
-- no expiry and @Just (Just minutes)@ stores that many minutes.
storePut ::
  Store ->
  Namespace ->
  Text ->
  Value ->
  IndexSpec ->
  Maybe (Maybe Double) ->
  IO (Either StoreError ())
storePut store namespace key value index ttl =
  runVoid store (OpPut putOp)
  where
    putOp =
      (defaultPutOp namespace key value)
        { putIndex = index
        , putTTL = ttl
        }

-- | Delete the item at a namespace and key.
storeDelete :: Store -> Namespace -> Text -> IO (Either StoreError ())
storeDelete store namespace key =
  runVoid store (OpPut putOp)
  where
    putOp =
      (defaultPutOp namespace key Null)
        { putValue = Nothing
        , putTTL = Nothing
        }

-- | List the namespaces that hold at least one item, with the prefix, suffix,
-- depth and pagination of a namespaces query.
storeListNamespaces ::
  Store ->
  NamespacesQuery ->
  IO (Either StoreError [Namespace])
storeListNamespaces store query =
  runOne store (OpListNamespaces listOp) $ \case
    ResultNamespaces found -> Right found
    other -> Left (unexpectedResult "namespace listing" other)
  where
    listOp =
      (defaultListNamespacesOp)
        { listConditions = namespaceConditions query
        , listMaxDepth = namespacesDepth query
        , listLimit = namespacesLimit query
        , listOffset = namespacesOffset query
        }

-- | Run one operation and extract its single result.
runOne ::
  Store ->
  Op ->
  (QueryResult -> Either StoreError a) ->
  IO (Either StoreError a)
runOne store op extract = do
  result <- storeBatch store [op]
  pure $ case result of
    Left failure -> Left failure
    Right [value] -> extract value
    Right values ->
      Left
        ( StoreBackendError
            ("expected one result for a store operation, got " <> Text.pack (show (length values)))
        )

-- | Run one operation whose result carries nothing, such as a put or a delete.
runVoid :: Store -> Op -> IO (Either StoreError ())
runVoid store op = do
  result <- storeBatch store [op]
  pure $ case result of
    Left failure -> Left failure
    Right [_] -> Right ()
    Right values ->
      Left
        ( StoreBackendError
            ("expected one result for a store operation, got " <> Text.pack (show (length values)))
        )

-- | Describe a result that does not have the shape the wrapper expected.
unexpectedResult :: Text -> QueryResult -> StoreError
unexpectedResult operation result =
  StoreBackendError
    ("unexpected result for " <> operation <> ": " <> Text.pack (show result))

-- | Resolve the refresh flag of a read: an explicit value wins, otherwise the
-- store's configuration decides and a store without one does not refresh.
effectiveRefresh :: Store -> Maybe Bool -> Bool
effectiveRefresh store requested =
  case requested of
    Just value -> value
    Nothing -> maybe False refreshOnRead (storeTTLConfig store)

-- | Build the listing conditions from the prefix and the suffix of a query.
namespaceConditions :: NamespacesQuery -> [MatchCondition]
namespaceConditions query = prefixConditions <> suffixConditions
  where
    prefixConditions =
      case namespacesPrefix query of
        Just path | not (null path) -> [MatchCondition MatchPrefix path]
        _ -> []
    suffixConditions =
      case namespacesSuffix query of
        Just path | not (null path) -> [MatchCondition MatchSuffix path]
        _ -> []

-- | Check the labels of a namespace against the namespace rules.
--
-- A label must be non-empty, must not contain a period and must not contain a
-- NUL character. The empty namespace has no labels and therefore passes: it is
-- the root prefix that reads accept, not a put target.
validateLabels :: Namespace -> Either StoreError ()
validateLabels (Namespace labels) = mapM_ validateLabel labels

-- | Check that a namespace is a valid put target.
--
-- A put target must pass 'validateLabels', must not be empty and must not start
-- with the reserved @langgraph@ label. The reserved label is otherwise ordinary:
-- a read accepts it at the root and a put accepts it after the first label.
validatePutTarget :: Namespace -> Either StoreError ()
validatePutTarget namespace@(Namespace labels) =
  case labels of
    [] -> Left (StoreNamespaceError "a put target cannot be the empty namespace")
    first : _
      | first == "langgraph" ->
          Left (StoreNamespaceError "a put target cannot start with the reserved label langgraph")
    _ -> validateLabels namespace

-- | Check the namespace of one operation against the namespace rules.
--
-- A get and a search validate the labels of their namespace and accept the
-- empty namespace as a read prefix; a put applies 'validatePutTarget', while a
-- deletion, which is a put with no value, uses the label rules and therefore
-- accepts the root and the reserved label; a listing validates the path of
-- every condition and accepts a @*@ wildcard. A batch calls this for every
-- operation before it executes any of them.
validateOp :: Op -> Either StoreError ()
validateOp = \case
  OpGet op -> validateLabels (getNamespace op)
  OpSearch op -> validateLabels (searchNamespace op)
  OpPut op -> case putValue op of
    Nothing -> validateLabels (putNamespace op)
    Just _ -> validatePutTarget (putNamespace op)
  OpListNamespaces op -> mapM_ validateCondition (listConditions op)
  where
    validateCondition = validateLabels . Namespace . matchPath

-- | Check one namespace label against the namespace rules.
validateLabel :: Text -> Either StoreError ()
validateLabel label
  | Text.null label =
      Left (StoreNamespaceError "a namespace label cannot be empty")
  | Text.any (== '.') label =
      Left (StoreNamespaceError "a namespace label cannot contain a period")
  | Text.any (== '\0') label =
      Left (StoreNamespaceError "a namespace label cannot contain a NUL character")
  | otherwise = Right ()
