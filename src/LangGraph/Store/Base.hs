-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The store interface: an item, a search result, the four operations,
-- time-to-live and index configuration, and the namespace rules.
module LangGraph.Store.Base
  ( Namespace (..)
  , StoreError (..)
  , validateLabels
  , validatePutTarget
  ) where

import Data.Text (Text)
import qualified Data.Text as Text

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
