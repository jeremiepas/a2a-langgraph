-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The merge rules for nested data and lists.
--
-- This module ports the Python @libs/core/langchain_core/utils/_merge.py@ of
-- langchain-core at commit @b76f7c3@. 'mergeDicts' walks the keys of the right
-- objects and, for a key present on both sides, either takes the right value,
-- keeps the left value or merges the two values by their type; 'mergeLists'
-- merges list elements that carry a compatible @index@; 'mergeObj' is the
-- two-value case of these rules for a text, an object or a list. A merge that the
-- Python source could not perform is a 'MergeError'.
module LangChain.Core.Messages.Merge
  ( MergeError (..)
  , mergeDicts
  , mergeLists
  , mergeObj
  ) where

import Data.Aeson (Object, Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (foldlM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (Scientific, isInteger)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector

-- | The error raised when the merge rules refuse two values.
--
-- The constructors mirror the Python @TypeError@ and @ValueError@, so a test
-- matches the constructor and the copied Python text.
data MergeError
  = MergeTypeError !Text
  -- ^ A merge the Python source reports as a @TypeError@: two values of a
  -- different type, or a value whose type cannot take part in the merge.
  | MergeValueError !Text
  -- ^ A merge the Python source reports as a @ValueError@: two unequal
  -- values that are neither texts, objects nor lists.
  deriving stock (Eq, Show)

-- | Merge a list of JSON objects into the first one.
--
-- The result is the left object updated with every right object in turn, so
-- @mergeDicts left [right1, right2]@ merges @right1@ into @left@ and then
-- @right2@ into the result. A missing key comes from the right side, a left
-- null is replaced by a non-null right value, a right null is ignored, and a
-- key present on both sides is merged by the rules of @mergePair@.
mergeDicts :: Map Text Value -> [Map Text Value] -> Either MergeError (Map Text Value)
mergeDicts initial others = foldlM mergeDictPair initial others

-- | Merge one right object into the running object.
mergeDictPair :: Map Text Value -> Map Text Value -> Either MergeError (Map Text Value)
mergeDictPair left right = foldlM insertKey left (Map.toList right)
  where
    insertKey merged (key, rightValue) =
      case Map.lookup key merged of
        -- A key only the right side holds comes from the right side.
        Nothing -> Right (Map.insert key rightValue merged)
        Just leftValue
          -- A left null is replaced by a non-null right value.
          | isNull leftValue && not (isNull rightValue) ->
              Right (Map.insert key rightValue merged)
          -- A right null is ignored.
          | isNull rightValue -> Right merged
          | otherwise -> mergePair key leftValue rightValue merged

-- | Merge one key whose value is present on both sides.
--
-- Two values of a different type are a 'MergeTypeError'. Two texts are
-- concatenated, except that an @index@ starting with @lc_@ is kept and @id@,
-- @output_version@ and @model_provider@ are kept when they are equal. Two
-- objects are merged by 'mergeDicts', two lists by 'mergeLists'. An equal
-- value is kept, two different booleans are a 'MergeTypeError', and two
-- integers add except that @index@, @created@ and @timestamp@ take the right
-- value. Any other pair is a 'MergeTypeError'.
mergePair :: Text -> Value -> Value -> Map Text Value -> Either MergeError (Map Text Value)
mergePair key leftValue rightValue merged
  | not (samePythonType leftValue rightValue) =
      Left (MergeTypeError (differentTypeText key))
  | otherwise = case (leftValue, rightValue) of
      (String leftText, String rightText) ->
        mergeTexts key leftText rightText merged
      (Object leftObject, Object rightObject) ->
        mergeNested key leftObject rightObject merged
      (Array leftArray, Array rightArray) ->
        mergeNestedLists key leftArray rightArray merged
      (Bool leftBool, Bool rightBool)
        | leftBool == rightBool -> Right merged
        | otherwise ->
            Left (MergeTypeError (unsupportedTypeText key "<class 'bool'>"))
      (Number leftNumber, Number rightNumber)
        | leftNumber == rightNumber -> Right merged
        | isInteger leftNumber && isInteger rightNumber ->
            mergeNumbers key leftNumber rightNumber merged
        | otherwise ->
            Left (MergeTypeError (unsupportedTypeText key "<class 'float'>"))
      _ -> Right merged
      -- Unreachable: the type check above refuses the mixed pairs and both
      -- nulls were already handled by mergeDictPair.

-- | The Python types the merge distinguishes.
--
-- A JSON boolean and a JSON number are different Python types, following
-- @type(True) is not type(1)@; integral and fractional numbers are compared by
-- their integrality in 'mergePair'.
samePythonType :: Value -> Value -> Bool
samePythonType Null Null = True
samePythonType (Bool _) (Bool _) = True
samePythonType (Number _) (Number _) = True
samePythonType (String _) (String _) = True
samePythonType (Array _) (Array _) = True
samePythonType (Object _) (Object _) = True
samePythonType _ _ = False

-- | Merge two texts, keeping the left value for the special keys.
mergeTexts :: Text -> Text -> Text -> Map Text Value -> Either MergeError (Map Text Value)
mergeTexts key leftText rightText merged
  | key == "index" && Text.isPrefixOf "lc_" leftText = Right merged
  | key `elem` equalTextKeys && leftText == rightText = Right merged
  | otherwise = Right (Map.insert key (String (leftText <> rightText)) merged)

-- | The text keys whose equal values are kept rather than concatenated.
equalTextKeys :: [Text]
equalTextKeys = ["id", "output_version", "model_provider"]

-- | Merge two integers, keeping the right value for the temporal keys.
mergeNumbers :: Text -> Scientific -> Scientific -> Map Text Value -> Either MergeError (Map Text Value)
mergeNumbers key leftNumber rightNumber merged
  | key `elem` lastWinsIntKeys = Right (Map.insert key (Number rightNumber) merged)
  | otherwise = Right (Map.insert key (Number (leftNumber + rightNumber)) merged)

-- | The integer keys that are kept from the right side instead of added.
lastWinsIntKeys :: [Text]
lastWinsIntKeys = ["index", "created", "timestamp"]

-- | Merge two nested objects with the same rules.
mergeNested :: Text -> Object -> Object -> Map Text Value -> Either MergeError (Map Text Value)
mergeNested key leftObject rightObject merged = do
  nestedMerged <- mergeDicts (objectToMap leftObject) [objectToMap rightObject]
  Right (Map.insert key (mapToValue nestedMerged) merged)

-- | Merge two nested lists with the list rules.
mergeNestedLists ::
  Text -> Vector Value -> Vector Value -> Map Text Value -> Either MergeError (Map Text Value)
mergeNestedLists key leftArray rightArray merged = do
  listMerged <- mergeLists (Just (Vector.toList leftArray)) [Just (Vector.toList rightArray)]
  case listMerged of
    Just mergedList -> Right (Map.insert key (Array (Vector.fromList mergedList)) merged)
    Nothing -> Right merged
    -- Unreachable: both lists are present here.

-- | Merge lists element by element.
--
-- An absent list is treated as empty, so @mergeLists Nothing [Nothing]@ is
-- @Nothing@ and an absent left list takes the first present right list. An
-- element that carries an integer @index@, or a text @index@ starting with
-- @lc_@, is merged into the first earlier element with the same index when
-- the identifiers are compatible; every other element is appended. The right
-- element enters the merge without its @type@ marker, and a non-standard
-- element becomes an @extras@ or @value@ payload of the earlier element.
mergeLists :: Maybe [Value] -> [Maybe [Value]] -> Either MergeError (Maybe [Value])
mergeLists initial others = foldlM addRight initial others
  where
    addRight :: Maybe [Value] -> Maybe [Value] -> Either MergeError (Maybe [Value])
    addRight Nothing Nothing = Right Nothing
    addRight Nothing (Just rightValues) = Right (Just rightValues)
    addRight (Just merged) Nothing = Right (Just merged)
    addRight (Just merged) (Just rightValues) =
      Just <$> foldlM addElement merged rightValues

    addElement :: [Value] -> Value -> Either MergeError [Value]
    addElement merged element = case element of
      Object elementObject
        | Just elementIndex <- KeyMap.lookup "index" elementObject
        , isMergeableIndex elementIndex ->
            insertByIndex merged elementObject elementIndex element
        | otherwise -> Right (merged ++ [element])
      _ -> Right (merged ++ [element])

    -- Merge an indexed right element into the first earlier element with the
    -- same index and a compatible identifier, or append it.
    insertByIndex :: [Value] -> Object -> Value -> Value -> Either MergeError [Value]
    insertByIndex merged elementObject elementIndex element =
      case findEarlier merged elementObject elementIndex of
        Nothing -> Right (merged ++ [element])
        Just (position, leftObject) -> do
          let leftMap = objectToMap leftObject
              rightMap = objectToMap elementObject
          mergedValue <- mergeDicts leftMap [newRightElement leftMap rightMap]
          Right (replaceAt position (mapToValue mergedValue) merged)

    -- The position and the object of the first earlier element whose index
    -- matches and whose identifier is compatible.
    findEarlier :: [Value] -> Object -> Value -> Maybe (Int, Object)
    findEarlier values elementObject elementIndex = go 0 values
      where
        go _ [] = Nothing
        go position (candidate : rest) = case candidate of
          Object candidateObject
            | Just candidateIndex <- KeyMap.lookup "index" candidateObject
            , candidateIndex == elementIndex
            , idsCompatible (objectToMap candidateObject) (objectToMap elementObject) ->
                Just (position, candidateObject)
          _ -> go (position + 1) rest

    -- The right element as it enters the dictionary merge. A non-standard
    -- right element next to a typed left element becomes an @extras@ payload
    -- when the left type differs from @non_standard@ and a @value@ payload
    -- otherwise; a standard right element drops its @type@ marker.
    newRightElement :: Map Text Value -> Map Text Value -> Map Text Value
    newRightElement leftMap rightMap
      | truthy (Map.lookup "type" leftMap)
      , Map.lookup "type" rightMap == Just (String "non_standard")
      , Just (Object valueObject) <- Map.lookup "value" rightMap
      , Just leftType <- Map.lookup "type" leftMap =
          let valueMap = Map.delete "type" (objectToMap valueObject)
           in case leftType of
                String "non_standard" ->
                    Map.insert
                      "value"
                      (mapToValue valueMap)
                      (Map.filterWithKey (\name _ -> name == "index") rightMap)
                _ -> Map.fromList [("extras", mapToValue valueMap)]
      | Map.member "type" rightMap = Map.delete "type" rightMap
      | otherwise = rightMap

    -- The Python truthiness test on the left @type@ value.
    truthy :: Maybe Value -> Bool
    truthy Nothing = False
    truthy (Just value) = case value of
      Null -> False
      Bool bool -> bool
      Number number -> number /= 0
      String text -> not (Text.null text)
      Array items -> not (Vector.null items)
      Object objectFields -> not (KeyMap.null objectFields)

    -- Whether an index can anchor the merge: an integral number or a text
    -- that starts with @lc_@.
    isMergeableIndex :: Value -> Bool
    isMergeableIndex (Number number) = isInteger number
    isMergeableIndex (String text) = Text.isPrefixOf "lc_" text
    isMergeableIndex _ = False

    -- The Python compatibility test @id in {None, ""}@ on either side, or two
    -- equal identifiers.
    idsCompatible :: Map Text Value -> Map Text Value -> Bool
    idsCompatible leftMap rightMap =
      idIncompatibleSet (Map.lookup "id" leftMap)
        || idIncompatibleSet (Map.lookup "id" rightMap)
        || Map.lookup "id" leftMap == Map.lookup "id" rightMap

    idIncompatibleSet :: Maybe Value -> Bool
    idIncompatibleSet Nothing = True
    idIncompatibleSet (Just Null) = True
    idIncompatibleSet (Just (String "")) = True
    idIncompatibleSet _ = False

    -- Replace the element at a position, keeping every other element.
    replaceAt :: Int -> Value -> [Value] -> [Value]
    replaceAt position value values =
      let (before, rest) = splitAt position values
       in case rest of
            (_target : after) -> before ++ (value : after)
            [] -> before
            -- Unreachable: the position comes from findEarlier.

-- | Merge two single JSON values, the two-value case of the object and list
-- rules.
--
-- The value that is present is returned when the other is null, so
-- @mergeObj left Nothing@ is @left@ and @mergeObj Nothing right@ is @right@.
-- Two values of a different type are a 'MergeValueError'. Two texts are
-- concatenated, two objects are merged by 'mergeDicts', and two lists by
-- 'mergeLists'. Any other pair that shares a type is a 'MergeValueError',
-- except that two equal values, such as two integers or two booleans, are
-- returned as the left value, following the final equality arm of the Python
-- @merge_obj@.
mergeObj :: Value -> Value -> Either MergeError Value
mergeObj left right
  | isNull right = Right left
  | isNull left = Right right
  | not (samePythonType left right) =
      Left (MergeValueError (incompatibleText left right))
  | otherwise = case (left, right) of
      (String leftText, String rightText) ->
        Right (String (leftText <> rightText))
      (Object leftObject, Object rightObject) ->
        mapToValue <$> mergeDicts (objectToMap leftObject) [objectToMap rightObject]
      (Array leftArray, Array rightArray) ->
        do
          listMerged <-
            mergeLists
              (Just (Vector.toList leftArray))
              [Just (Vector.toList rightArray)]
          case listMerged of
            Just mergedList -> Right (Array (Vector.fromList mergedList))
            Nothing ->
              Left (MergeValueError onlyMergeableText)
              -- Unreachable: both arrays are present, so the merge keeps its
              -- elements.
      _
        | left == right -> Right left
        | otherwise -> Left (MergeValueError onlyMergeableText)

-- | The @not compatible!@ text of the Python @merge_obj@ when two values have a
-- different type: @<class 'left'> and <class 'right'> are not compatible!@.
incompatibleText :: Value -> Value -> Text
incompatibleText left right =
  "<class '" <> pythonTypeName left <> "'>"
    <> " and "
    <> "<class '" <> pythonTypeName right <> "'>"
    <> " are not compatible!"

-- | The Python name of the type a JSON value represents.
pythonTypeName :: Value -> Text
pythonTypeName Null = "NoneType"
pythonTypeName (Bool _) = "bool"
pythonTypeName (Number number)
  | isInteger number = "int"
  | otherwise = "float"
pythonTypeName (String _) = "str"
pythonTypeName (Array _) = "list"
pythonTypeName (Object _) = "dict"

-- | The @Only str, dict, list, and None can be merged!@ text of the Python
-- @merge_obj@ when two values share a type but none of the mergeable ones.
onlyMergeableText :: Text
onlyMergeableText = "Only str, dict, list, and None can be merged!"

-- | Whether a JSON value is null.
isNull :: Value -> Bool
isNull Null = True
isNull _ = False

-- | Read a JSON object as the map the merge works on.
objectToMap :: Object -> Map Text Value
objectToMap objectFields =
  Map.fromList [(Key.toText key, value) | (key, value) <- KeyMap.toList objectFields]

-- | Write a merged map back as a JSON value.
mapToValue :: Map Text Value -> Value
mapToValue values =
  Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- Map.toList values])

-- | The @different type@ message of the Python @merge_dicts@.
differentTypeText :: Text -> Text
differentTypeText key =
  "additional_kwargs[\""
    <> key
    <> "\"] already exists in this message, but with a different type."

-- | The @unsupported type@ message of the Python @merge_dicts@.
unsupportedTypeText :: Text -> Text -> Text
unsupportedTypeText key typeName =
  "Additional kwargs key "
    <> key
    <> " already exists in left dict and value has unsupported type "
    <> typeName
    <> "."
