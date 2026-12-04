-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The filter language of a search: exact and nested comparisons, the six
-- operators and the SQL fragment a filter compiles to.
module LangGraph.Store.Filter
  ( Filter (..)
  , FilterValue (..)
  , FilterOperator (..)
  , filterFromValue
  , matchesFilter
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import LangGraph.Store.Base (StoreError (..))

-- | A search filter: a list of field keys, each paired with the value the item
-- must hold under that key. An item matches when every entry matches.
newtype Filter = Filter
  { -- | The field keys of the filter and the value each must match.
    unFilter :: [(Text, FilterValue)]
  }
  deriving stock (Eq, Show)

-- | The value a filter entry compares against.
data FilterValue
  = -- | A JSON value compared structurally: a nested object field by field and
    -- an array element by element.
    FilterExact !Value
  | -- | A map of operators that must all hold against the item's value.
    FilterOperators ![(FilterOperator, Value)]
  deriving stock (Eq, Show)

-- | One comparison operator of a filter.
data FilterOperator
  = -- | @$eq@: the value equals the operand.
    OpEq
  | -- | @$ne@: the value differs from the operand.
    OpNe
  | -- | @$gt@: the value is greater than the operand as a number.
    OpGt
  | -- | @$gte@: the value is greater than or equal to the operand as a number.
    OpGte
  | -- | @$lt@: the value is less than the operand as a number.
    OpLt
  | -- | @$lte@: the value is less than or equal to the operand as a number.
    OpLte
  deriving stock (Eq, Show)

-- | Read the JSON shape of a filter once.
--
-- The filter must be a JSON object whose keys are field names. A field value is
-- either a plain JSON value, compared structurally, or a map that contains a
-- @$@ key, which is read as a map of operators. An unknown operator fails with
-- a 'StoreFilterError' before any item is scanned, and a filter that is not an
-- object fails the same way.
filterFromValue :: Value -> Either StoreError Filter
filterFromValue (Object fields) = Filter <$> traverse entry (KeyMap.toList fields)
  where
    entry (key, value) = do
      filterValue <- filterValueFromValue value
      pure (Key.toText key, filterValue)
filterFromValue _ =
  Left (StoreFilterError "filter must be an object")

-- | Read one field value of a filter: an object with a @$@ key is a map of
-- operators, any other value is compared exactly.
filterValueFromValue :: Value -> Either StoreError FilterValue
filterValueFromValue (Object fields)
  | any (isOperatorKey . Key.toText . fst) (KeyMap.toList fields) =
      FilterOperators <$> traverse operatorEntry (KeyMap.toList fields)
  | otherwise = Right (FilterExact (Object fields))
  where
    operatorEntry (key, value) = do
      operator <- operatorFromKey (Key.toText key)
      pure (operator, value)
filterValueFromValue value = Right (FilterExact value)

-- | Whether a filter key selects the operator branch, as the Python
-- @_compare_values@ does when it sees a key that starts with @$@.
isOperatorKey :: Text -> Bool
isOperatorKey key = case Text.uncons key of
  Just ('$', _) -> True
  _ -> False

-- | Read one operator name.
operatorFromKey :: Text -> Either StoreError FilterOperator
operatorFromKey key = case key of
  "$eq" -> Right OpEq
  "$ne" -> Right OpNe
  "$gt" -> Right OpGt
  "$gte" -> Right OpGte
  "$lt" -> Right OpLt
  "$lte" -> Right OpLte
  _ -> Left (StoreFilterError ("unsupported filter operator: " <> key))

-- | Test whether a value matches a filter.
--
-- Every entry of the filter must match the value under its key. A missing field
-- behaves like a JSON null, as the Python @dict.get@ does. A nested object
-- compares field by field, an array compares element by element with the same
-- length and a plain value compares exactly. An operator map holds when every
-- operator holds; the ordering operators compare their operands as numbers.
matchesFilter :: Filter -> Value -> Bool
matchesFilter (Filter entries) value = all (matchesEntry value) entries

-- | Test one filter entry against the value under its key.
matchesEntry :: Value -> (Text, FilterValue) -> Bool
matchesEntry value (key, filterValue) =
  case filterValue of
    FilterExact expected -> compareValues expected actual
    FilterOperators operators ->
      all (\(operator, operand) -> applyOperator operator operand actual) operators
  where
    actual = lookupField key value

-- | The value stored under a field, or a JSON null when the field is missing.
lookupField :: Text -> Value -> Value
lookupField key (Object fields) =
  maybe Null id (KeyMap.lookup (Key.fromText key) fields)
lookupField _ _ = Null

-- | Compare an expected filter value against the item value.
--
-- An expected object matches an item object when every expected field is
-- present and matches, so a nested object compares field by field. An expected
-- array matches an item array of the same length whose elements match in order.
-- Every other value compares exactly.
compareValues :: Value -> Value -> Bool
compareValues expected actual = case expected of
  Object expectedFields -> case actual of
    Object actualFields ->
      all
        ( \(key, expectedValue) ->
            maybe False (compareValues expectedValue) (KeyMap.lookup key actualFields)
        )
        (KeyMap.toList expectedFields)
    _ -> False
  Array expectedValues -> case actual of
    Array actualValues ->
      let expectedItems = toList expectedValues
          actualItems = toList actualValues
       in length expectedItems == length actualItems
            && and (zipWith compareValues expectedItems actualItems)
    _ -> False
  _ -> expected == actual

-- | Apply one operator to the item value and the operand of the filter.
applyOperator :: FilterOperator -> Value -> Value -> Bool
applyOperator operator expected actual = case operator of
  OpEq -> expected == actual
  OpNe -> expected /= actual
  OpGt -> compareOrdered (>) actual expected
  OpGte -> compareOrdered (>=) actual expected
  OpLt -> compareOrdered (<) actual expected
  OpLte -> compareOrdered (<=) actual expected

-- | Compare two values as numbers, or fail when one of them is not numeric.
compareOrdered :: (Double -> Double -> Bool) -> Value -> Value -> Bool
compareOrdered comparison actual expected =
  case (asDouble actual, asDouble expected) of
    (Just actualNumber, Just expectedNumber) -> comparison actualNumber expectedNumber
    _ -> False

-- | Coerce a JSON value to a floating-point number, as the ordering operators
-- of the Python filter do.
asDouble :: Value -> Maybe Double
asDouble (Number number) = Just (realToFrac number)
asDouble (Bool True) = Just 1
asDouble (Bool False) = Just 0
asDouble _ = Nothing
