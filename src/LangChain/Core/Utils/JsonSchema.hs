-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | JSON schema reference resolution.
--
-- This module ports @libs/core/langchain_core/utils/json_schema.py@. A schema
-- sent to a provider may carry @$ref@ values that point into its own
-- definitions. The module inlines those references before the schema leaves
-- the library.
--
-- The default mode leaves the @$defs@ section in place and resolves the
-- references outside it. An explicit skip list walks every key instead, so the
-- caller can fully inline a self-contained schema. A mixed reference, which
-- carries extra keys beside @$ref@, is merged with its target, the extra keys
-- winning.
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
import Data.Set (Set)
import qualified Data.Set as Set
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
-- by a copy of its target. A mixed reference, which also carries other keys, is
-- replaced by the target merged with those keys, the other keys winning. The
-- second argument selects the recursion mode:
--
-- * 'Nothing' uses the default mode. The @$defs@ section is left in place and
--   only the references outside it are resolved.
-- * @Just keys@ walks every key, skipping only the given ones, so a schema is
--   fully inlined.
--
-- A reference that does not start with @#@ fails with 'ReferenceNotFragment'
-- and a reference whose target is absent fails with 'ReferenceMissing'.
--
-- A cycle, such as a @User@ definition whose @friend@ property refers back to
-- @User@, terminates because the references currently being resolved are
-- tracked. When a reference is met again, only its non-reference keys are kept.
dereferenceRefs :: Value -> Maybe [Text] -> Either JsonSchemaError Value
dereferenceRefs schema skipKeys =
  resolveValue schema keysToSkip Set.empty schema
  where
    keysToSkip = fromMaybe ["$defs"] skipKeys

-- | Resolve the references of a value recursively.
--
-- An object that carries a @$ref@ string is replaced by the resolved target of
-- that reference, merged with any other keys the object carries. Any other
-- object is walked key by key, except for the keys of the skip list, whose
-- value is kept as it is. An array is walked element by element and a primitive
-- value is returned unchanged. The set holds the references currently being
-- resolved, so a repeated reference breaks its cycle.
resolveValue
  :: Value
  -> [Text]
  -> Set Text
  -> Value
  -> Either JsonSchemaError Value
resolveValue fullSchema skipKeys processed value =
  case value of
    Object object ->
      case KeyMap.lookup "$ref" object of
        Just (String refPath) ->
          resolveMixedReference fullSchema skipKeys processed object refPath
        _ -> Object <$> traverseObject fullSchema skipKeys processed object
    Array values ->
      Array <$> traverse (resolveValue fullSchema skipKeys processed) values
    _ -> Right value

-- | Resolve a reference that may be accompanied by extra keys.
--
-- A pure reference has no key besides @$ref@ and is replaced by its resolved
-- target. A mixed reference carries extra keys: its resolved target provides
-- the base keys and the resolved extra keys are merged over them, so the extra
-- keys win. When the target is not an object, only the extra keys remain.
--
-- When the reference is already being resolved, it is part of a cycle: its
-- target is not followed again and only its non-reference keys are kept,
-- resolved in their turn.
resolveMixedReference
  :: Value
  -> [Text]
  -> Set Text
  -> KeyMap.KeyMap Value
  -> Text
  -> Either JsonSchemaError Value
resolveMixedReference fullSchema skipKeys processed object refPath
  | refPath `Set.member` processed =
      Object <$> traverseObject fullSchema skipKeys processed extraProperties
  | otherwise = do
      target <-
        resolveReference
          fullSchema
          skipKeys
          (Set.insert refPath processed)
          refPath
      if KeyMap.null extraProperties
        then Right target
        else do
          processedExtra <-
            traverseObject fullSchema skipKeys processed extraProperties
          Right (mergeReference target processedExtra)
  where
    extraProperties = KeyMap.delete "$ref" object

-- | Merge a resolved reference target with the extra keys of a mixed
-- reference, the extra keys winning.
mergeReference :: Value -> KeyMap.KeyMap Value -> Value
mergeReference target extraProperties =
  Object $ case target of
    Object object -> KeyMap.union extraProperties object
    _ -> extraProperties

-- | Resolve a reference by inlining the target it names.
--
-- The reference is added to the processed set before its target is walked, so
-- a reference that occurs inside its own target is detected as a cycle.
resolveReference
  :: Value
  -> [Text]
  -> Set Text
  -> Text
  -> Either JsonSchemaError Value
resolveReference fullSchema skipKeys processed refPath = do
  target <- retrieveRef refPath fullSchema
  resolveValue fullSchema skipKeys processed target

-- | Walk an object, resolving the references of every key outside the skip
-- list.
traverseObject
  :: Value
  -> [Text]
  -> Set Text
  -> KeyMap.KeyMap Value
  -> Either JsonSchemaError (KeyMap.KeyMap Value)
traverseObject fullSchema skipKeys processed object =
  KeyMap.fromList
    <$> traverse resolveEntry (KeyMap.toList object)
  where
    resolveEntry (key, value)
      | shouldSkip (Key.toText key) = Right (key, value)
      | otherwise =
          (key,) <$> resolveValue fullSchema skipKeys processed value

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
