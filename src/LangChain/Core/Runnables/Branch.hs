-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The branch runnable, which selects one of several runnables by conditions,
-- following @RunnableBranch@ of @runnables/branch.py@.
--
-- 'runnableBranch' takes at least one condition and body pair and a default
-- body, so it cannot be built with too few branches. 'runnableBranchFrom'
-- takes the arguments the way Python does, as a list whose last element is the
-- default, and refuses fewer than two with 'BranchArity'. The arms are written
-- with 'branchCase' and 'branchDefault', which coerce a runnable or a callable.
--
-- The branch opens one chain run named @RunnableBranch@. It evaluates the
-- conditions in order, each as a child of that run with the tag
-- @condition:<n>@; the first condition that holds selects its body, which runs
-- on the original input with the tag @branch:<n>@; the default runs with the
-- tag @branch:default@ when no condition holds. A condition holds when its
-- output is truthy in the Python sense. The failure of a condition or of the
-- selected body is raised unchanged.
module LangChain.Core.Runnables.Branch
  ( runnableBranch
  , BranchArm
  , branchCase
  , branchDefault
  , runnableBranchFrom
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import LangChain.Core.Runnables.Base
  ( CoerceToRunnable (..)
  , childConfig
  , mkRunnable
  , withChainRun
  )
import LangChain.Core.Runnables.Types
  ( Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  )

-- | One argument of a branch: a condition with its body, or the default body.
data BranchArm
  = BranchCase ValueRunnable ValueRunnable
  | BranchDefault ValueRunnable

-- | A condition and its body, each coerced from a runnable or a callable.
branchCase :: (CoerceToRunnable c, CoerceToRunnable b) => c -> b -> BranchArm
branchCase condition body = BranchCase (coerceToRunnable condition) (coerceToRunnable body)

-- | The default body, coerced from a runnable or a callable.
branchDefault :: CoerceToRunnable b => b -> BranchArm
branchDefault = BranchDefault . coerceToRunnable

-- | Build a branch the way Python does, from its arguments, the last one being
-- the default.
--
-- Fewer than two arguments fail with 'BranchArity'
-- (@RunnableBranch requires at least two branches@), and so does a list whose
-- last argument is not the default or whose other arguments are not pairs.
runnableBranchFrom :: [BranchArm] -> Either RunnablesError ValueRunnable
runnableBranchFrom arms = case reverse arms of
  BranchDefault defaultBody : earlier ->
    case traverse caseOf (reverse earlier) of
      Just (first : rest) -> Right (runnableBranch (first :| rest) defaultBody)
      _ -> Left BranchArity
  _ -> Left BranchArity
  where
    caseOf (BranchCase condition body) = Just (condition, body)
    caseOf (BranchDefault _) = Nothing

-- | Build a branch from its condition and body pairs and its default body.
runnableBranch :: NonEmpty (ValueRunnable, ValueRunnable) -> ValueRunnable -> ValueRunnable
runnableBranch pairs defaultBody = mkRunnable name call
  where
    name = "RunnableBranch"
    numbered = zip [1 :: Int ..] (NonEmpty.toList pairs)
    tag prefix n = Just (prefix <> Text.pack (show n))
    call input config =
      withChainRun config name input id $ \run ->
        let select [] =
              runnableInvoke defaultBody input (childConfig run (Just "branch:default") config)
            select ((n, (condition, body)) : rest) = do
              holds <- runnableInvoke condition input (childConfig run (tag "condition:" n) config)
              if truthy holds
                then runnableInvoke body input (childConfig run (tag "branch:" n) config)
                else select rest
         in select numbered

-- | Whether a condition output holds, following the truthiness of Python.
truthy :: Value -> Bool
truthy = \case
  Bool b -> b
  Null -> False
  Number n -> n /= 0
  String s -> not (Text.null s)
  Array a -> not (null a)
  Object o -> not (KeyMap.null o)
