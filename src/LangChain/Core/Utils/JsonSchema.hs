-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | JSON schema reference resolution.
--
-- A schema sent to a provider may carry @$ref@ values that point into its own
-- definitions. This module inlines those references before the schema leaves
-- the library, following @libs/core/langchain_core/utils/json_schema.py@.
--
-- The default mode leaves the @$defs@ section in place and resolves the
-- references outside it. An explicit skip list walks every key instead, so the
-- caller can fully inline a self-contained schema.
module LangChain.Core.Utils.JsonSchema
  ( JsonSchemaError (..)
  , dereferenceRefs
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Text.Read (readMaybe)

-- | A reference that cannot be resolved.
--
-- 'ReferenceNotFragment' names a path that is not a URI fragment, meaning it
-- does not start with @#@. 'ReferenceMissing' names a fragment whose target
-- does not exist in the schema.
data JsonSchemaError
  = -- | The reference path does not start with @#@.
    ReferenceNotFragment !Text
  | -- | The reference path does not name an object in the schema.
    ReferenceMissing !Text
  deriving stock (Eq, Show)

-- | Inline the @$ref@ values of a JSON schema.
--
-- A pure reference, an object whose only meaningful key is @$ref@, is replaced
-- by a copy of its target. The second argument selects the recursion mode:
--
-- * 'Nothing' uses the default mode. The @$defs@ section is left in place and
--   only the references outside it are resolved.
-- * @Just keys@ walks every key, skipping only the given ones, so a schema is
--   fully inlined.
--
-- A reference that does not start with @#@ fails with 'ReferenceNotFragment'
-- and a reference whose target is absent fails with 'ReferenceMissing'.
dereferenceRefs :: Value -> Maybe [Text] -> Either JsonSchemaError Value
dereferenceRefs schema skipKeys =
  resolveValue fullSchema (fromMaybe ["$defs"] skipKeys) schema
  where
    fullSchema = schema

-- | Resolve the references of a value recursively.
--
-- An object that carries a @$ref@ string is replaced by the resolved target of
-- that reference. Any other object is walked key by key, except for the keys
-- of the skip list, whose value is kept as it is. An array is walked element by
-- element and a primitive value is returned unchanged.
resolveValue :: Value -> [Text] -> Value -> Either JsonSchemaError Value
resolveValue fullSchema skipKeys value =
  case value of
    Object object ->
      case KeyMap.lookup "$ref" object of
        Just (String refPath) -> resolveReference fullSchema skipKeys refPath
        _ -> Object <$> traverseObject fullSchema skipKeys object
    Array values -> Array <$> traverse (resolveValue fullSchema skipKeys) values
    _ -> Right value

-- | Resolve a reference by inlining the target it names.
resolveReference :: Value -> [Text] -> Text -> Either JsonSchemaError Value
resolveReference fullSchema skipKeys refPath = do
  target <- retrieveRef refPath fullSchema
  resolveValue fullSchema skipKeys target

-- | Walk an object, resolving the references of every key outside the skip
-- list.
traverseObject
  :: Value
  -> [Text]
  -> KeyMap.KeyMap Value
  -> Either JsonSchemaError (KeyMap.KeyMap Value)
traverseObject fullSchema skipKeys object =
  KeyMap.fromList
    <$> traverse resolveEntry (KeyMap.toList object)
  where
    resolveEntry (key, value)
      | shouldSkip (Key.toText key) = Right (key, value)
      | otherwise =
          (key,) <$> resolveValue fullSchema skipKeys value

    shouldSkip name = name `elem` skipKeys

-- | Retrieve the value a reference path names.
--
-- The path is a URI fragment, so it must start with @#@. The fragment is a
-- JSON pointer whose components address object members and array indices.
retrieveRef :: Text -> Value -> Either JsonSchemaError Value
retrieveRef path schema
  | not ("#" `Text.isPrefixOf` path) = Left (ReferenceNotFragment path)
  | otherwise = go (pointerComponents (Text.drop 1 path)) schema
  where
    go [] current = Right current
    go (component : rest) current =
      case current of
        Object object ->
          case KeyMap.lookup (fromText component) object of
            Just next -> go rest next
            Nothing -> Left (ReferenceMissing path)
        Array values ->
          case readMaybe (Text.unpack component) of
            Just index
              | index >= 0 ->
                  case drop index (toList values) of
                    next : _ -> go rest next
                    [] -> Left (ReferenceMissing path)
            _ -> Left (ReferenceMissing path)
        _ -> Left (ReferenceMissing path)

-- | The components of a JSON pointer fragment, without its leading @#@.
pointerComponents :: Text -> [Text]
pointerComponents fragment
  | Text.null fragment = []
  | otherwise =
      map unescape (Text.splitOn "/" (Text.drop 1 fragment))

-- | Undo the escaping of a JSON pointer component.
unescape :: Text -> Text
unescape = Text.replace "~0" "~" . Text.replace "~1" "/"
