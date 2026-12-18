-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The coercion of a node timeout into a timeout policy.
module LangGraph.Pregel.Timeout
  ( TimeoutValue (..)
  , coerceTimeoutPolicy
  , runWithTimeout
  ) where

import Control.Exception (throwIO)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Types
  ( GraphError (NodeTimeoutError)
  , TimeoutKind (..)
  , TimeoutPolicy (..)
  , mkTimeoutPolicy
  )
import System.Timeout (timeout)

-- | A node timeout as a caller gives it: a time span (a number of seconds, or
-- any 'NominalDiffTime' such as 250 milliseconds) or an existing policy.
data TimeoutValue
  = -- | A scalar time span, which becomes the run timeout.
    TimeoutDuration NominalDiffTime
  | -- | An existing timeout policy, kept as it is.
    TimeoutExisting TimeoutPolicy
  deriving stock (Eq, Show)

-- | Normalize an optional timeout into an optional timeout policy.
--
-- An absent value stays absent, a scalar becomes the run timeout of a new
-- policy, and a valid existing policy is returned unchanged. A run timeout or
-- an idle timeout of zero or less is rejected with an 'InvalidUpdateError'
-- (@run_timeout must be greater than 0@ or @idle_timeout must be greater than
-- 0@). The 'TimeoutPolicy' constructor is public, so an existing policy is
-- validated again through 'mkTimeoutPolicy', keeping its refresh mode, as the
-- Python @TimeoutPolicy@ validates every instance.
coerceTimeoutPolicy :: Maybe TimeoutValue -> Either GraphError (Maybe TimeoutPolicy)
coerceTimeoutPolicy Nothing = Right Nothing
coerceTimeoutPolicy (Just (TimeoutExisting policy)) = do
  checked <- mkTimeoutPolicy (timeoutPolicyRunTimeout policy) (timeoutPolicyIdleTimeout policy)
  pure (Just checked {timeoutPolicyRefreshMode = timeoutPolicyRefreshMode policy})
coerceTimeoutPolicy (Just (TimeoutDuration seconds)) =
  Just <$> mkTimeoutPolicy (Just seconds) Nothing

-- | Run one attempt of the node of the given name under its timeout policy.
--
-- Without a policy the attempt runs unchanged. Otherwise the attempt is
-- stopped when the shorter of its run timeout and idle timeout expires, and
-- fails with a 'NodeTimeoutError' carrying the node name, that timeout and its
-- kind. Without progress signals an attempt is idle for its whole duration, so
-- the idle timeout bounds it like the run timeout. The error is an ordinary
-- exception, so a retry policy can accept it on the next attempt.
runWithTimeout :: Text -> Maybe TimeoutPolicy -> IO a -> IO a
runWithTimeout _ Nothing action = action
runWithTimeout name (Just policy) action =
  case catMaybes
    [ (\t -> (t, TimeoutRun)) <$> timeoutPolicyRunTimeout policy
    , (\t -> (t, TimeoutIdle)) <$> timeoutPolicyIdleTimeout policy
    ] of
    [] -> action
    limits -> do
      let (limit, kind) = minimum limits
          micros = ceiling (realToFrac limit * 1.0e6 :: Double)
      result <- timeout micros action
      maybe (throwIO (NodeTimeoutError name limit kind)) pure result
