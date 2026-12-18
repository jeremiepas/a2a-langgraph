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
  ) where

import Data.Time.Clock (NominalDiffTime)
import LangGraph.Types (GraphError, TimeoutPolicy, mkTimeoutPolicy)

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
-- policy, and an existing policy is returned unchanged. A scalar of zero or
-- less is rejected with an invalid-value error, @run_timeout must be greater
-- than 0@.
coerceTimeoutPolicy :: Maybe TimeoutValue -> Either GraphError (Maybe TimeoutPolicy)
coerceTimeoutPolicy Nothing = Right Nothing
coerceTimeoutPolicy (Just (TimeoutExisting policy)) = Right (Just policy)
coerceTimeoutPolicy (Just (TimeoutDuration seconds)) =
  Just <$> mkTimeoutPolicy (Just seconds) Nothing
