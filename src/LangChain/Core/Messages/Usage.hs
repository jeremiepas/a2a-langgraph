-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The recursive integer operation shared by usage addition and subtraction.
--
-- The operation follows the Python @_dict_int_op@: two objects are combined key
-- by key, a key on only one side is combined with the default count, two
-- integers are combined with the supplied function and two objects recurse. Any
-- other pair of values is a 'UsageTypeError', and a recursion that reaches the
-- maximum depth is a 'UsageDepthExceeded'.
module LangChain.Core.Messages.Usage
  ( UsageError (..)
  , usageMaxDepth
  , dictIntOp
  ) where

import Data.Aeson (Value (..), fromJSON)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Text (Text)

-- | The error raised by 'dictIntOp'.
data UsageError
  = UsageTypeError !Text
  -- ^ Two values that are neither a pair of integers nor a pair of objects.
  | UsageDepthExceeded !Int
  -- ^ The recursion reached the maximum depth.
  deriving stock (Eq, Show)

-- | The maximum recursion depth of 'dictIntOp'.
--
-- A call whose depth is at least this value fails with 'UsageDepthExceeded',
-- matching the Python @max_depth@ default of 100.
usageMaxDepth :: Int
usageMaxDepth = 100

-- | Apply an integer operation to the corresponding values of two objects.
--
-- The first 'Int' is the count used for a key that only one side holds and the
-- second is the current recursion depth, which the top-level caller passes as
-- zero. A key present on both sides with two integers is combined by the
-- operation, a key present on both sides with two objects recurses one level
-- deeper, and a key present on only one side is combined with the default
-- (or recursed into with an empty object). Any other value is a
-- 'UsageTypeError'; a fractional JSON number counts as a type error too.
dictIntOp ::
  (Int -> Int -> Int) ->
  Int ->
  Int ->
  Value ->
  Value ->
  Either UsageError Value
dictIntOp _ _ depth _ _
  | depth >= usageMaxDepth = Left (UsageDepthExceeded usageMaxDepth)
dictIntOp operation defaultValue depth (Object leftObject) (Object rightObject) =
  Object . KeyMap.fromList <$> traverse combine keys
  where
    keys =
      KeyMap.keys leftObject
        <> filter (not . (`KeyMap.member` leftObject)) (KeyMap.keys rightObject)

    combine key =
      (,) key
        <$> combineValue
          (KeyMap.lookup key leftObject)
          (KeyMap.lookup key rightObject)

    combineValue (Just leftValue) (Just rightValue) =
      case (asInt leftValue, asInt rightValue) of
        (Just leftInt, Just rightInt) ->
          Right (intValue (operation leftInt rightInt))
        _ ->
          case (leftValue, rightValue) of
            (Object _, Object _) ->
              dictIntOp operation defaultValue (depth + 1) leftValue rightValue
            _ -> Left typeError
    combineValue (Just leftValue) Nothing =
      case asInt leftValue of
        Just leftInt -> Right (intValue (operation leftInt defaultValue))
        Nothing ->
          case leftValue of
            Object _ ->
              dictIntOp
                operation
                defaultValue
                (depth + 1)
                leftValue
                (Object mempty)
            _ -> Left typeError
    combineValue Nothing (Just rightValue) =
      case asInt rightValue of
        Just rightInt -> Right (intValue (operation defaultValue rightInt))
        Nothing ->
          case rightValue of
            Object _ ->
              dictIntOp
                operation
                defaultValue
                (depth + 1)
                (Object mempty)
                rightValue
            _ -> Left typeError
    combineValue Nothing Nothing = Right Null
dictIntOp _ _ _ _ _ = Left typeError

-- | Read a JSON value as an integer, rejecting every other type.
asInt :: Value -> Maybe Int
asInt value =
  case fromJSON value of
    Success count -> Just count
    Error _ -> Nothing

-- | Write an integer as a JSON number.
intValue :: Int -> Value
intValue = Number . fromIntegral

-- | The error raised when a value is neither an integer nor an object.
typeError :: UsageError
typeError = UsageTypeError "Only dict and int values are supported"
