-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The branch runnable, which selects one of several runnables by conditions.
--
-- Holds 'runnableBranch', which is built from condition and body arms followed by
-- a default body, evaluates the conditions in order, and runs the body of the
-- first condition that holds on the original input, or the default when none
-- holds. The arms are written with 'branchCase' and 'branchDefault', which coerce
-- a runnable or a callable into a 'ValueRunnable'.
module LangChain.Core.Runnables.Branch
  ( BranchArm
  , branchCase
  , branchDefault
  , runnableBranch
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Text as T
import LangChain.Core.Runnables.Base
  (CoerceToRunnable (coerceToRunnable), Runnable (..), ValueRunnable, invoke)
import LangChain.Core.Runnables.Config (Error (..), RunnableConfig (..))

-- | One argument of a branch: a condition with its body, or the default body.
data BranchArm
  = -- | A condition and the body it selects.
    BranchCase ValueRunnable ValueRunnable
  | -- | The default body, run when no condition holds.
    BranchDefault ValueRunnable

-- | A condition and its body, each coerced from a runnable or a callable.
branchCase :: (CoerceToRunnable c, CoerceToRunnable b) => c -> b -> BranchArm
branchCase condition body = BranchCase (coerceToRunnable condition) (coerceToRunnable body)

-- | The default body, coerced from a runnable or a callable.
branchDefault :: CoerceToRunnable b => b -> BranchArm
branchDefault = BranchDefault . coerceToRunnable

-- | Build a branch from its arms, the last one being the default.
--
-- At least two arms are required, and the last one must be the default made with
-- 'branchDefault'; otherwise the construction fails with
-- "RunnableBranch requires at least two branches" or
-- "RunnableBranch default must be a runnable, callable or mapping". On an invoke
-- the conditions are evaluated in order, each with the tag @condition:n@ counted
-- from 1; the first one that holds selects its body, which receives the original
-- input with the tag @branch:n@; later conditions are not evaluated. The default
-- runs with the tag @branch:default@ when no condition holds. The error of a
-- condition or of the selected body is returned unchanged.
runnableBranch :: [BranchArm] -> Either Error ValueRunnable
runnableBranch arms
  | length arms < 2 = Left (Error "RunnableBranch requires at least two branches")
  | otherwise = case (init arms, last arms) of
      (cases, BranchDefault defaultBody) ->
        case traverse caseOf cases of
          Just pairs -> Right (branchRunnable pairs defaultBody)
          Nothing -> Left (Error "RunnableBranch branches must be (condition, runnable) pairs")
      _ -> Left (Error "RunnableBranch default must be a runnable, callable or mapping")
  where
    caseOf (BranchCase c b) = Just (c, b)
    caseOf (BranchDefault _) = Nothing

-- | The runnable that evaluates the pairs in order and falls back to the default.
branchRunnable :: [(ValueRunnable, ValueRunnable)] -> ValueRunnable -> ValueRunnable
branchRunnable pairs defaultBody =
  Runnable
    { run = Nothing
    , step = \input config -> select (zip [1 :: Int ..] pairs) input config
    , stream = Nothing
    , customBatch = Nothing
    }
  where
    -- | Evaluate the remaining conditions in order and run the first selected body.
    select [] input config =
      invoke defaultBody (tagged "branch:default" config) input
    select ((n, (condition, body)) : rest) input config =
      case invoke condition (tagged ("condition:" <> T.pack (show n)) config) input of
        Left err -> Left err
        Right result
          | truthy result -> invoke body (tagged ("branch:" <> T.pack (show n)) config) input
          | otherwise -> select rest input config
    tagged tag config = config { tags = tags config ++ [tag] }

-- | Whether a condition result holds, following the truthiness of Python.
truthy :: Value -> Bool
truthy value = case value of
  Bool b -> b
  Null -> False
  Number n -> n /= 0
  String s -> not (T.null s)
  Array a -> not (null a)
  Object o -> not (KeyMap.null o)
