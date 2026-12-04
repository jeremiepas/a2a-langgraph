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
  , validateLabels
  , validatePutTarget
  ) where

import Data.Aeson (Value)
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
  , -- | The interval of the background sweeper in minutes, or 'Nothing' for no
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
