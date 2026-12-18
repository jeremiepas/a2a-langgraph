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
-- | Structured concurrency helpers and the chaining of action handles.
module LangGraph.Concurrency
  ( AsyncHandle (..)
  , submitAsync
  , waitAsync
  , chainAsync
  ) where

import Control.Concurrent.Async (Async, async, asyncWithUnmask, cancel, wait)
import Control.Exception (onException)

-- | A handle on a running action; it can be waited on. It wraps an 'Async', so
-- no second future type is exposed.
newtype AsyncHandle a = AsyncHandle {handleAsync :: Async a}

-- | Start an action in a new task and return its handle at once.
submitAsync :: IO a -> IO (AsyncHandle a)
submitAsync action = AsyncHandle <$> async action

-- | Wait for the action of a handle; return its result or re-throw its failure.
waitAsync :: AsyncHandle a -> IO a
waitAsync (AsyncHandle a) = wait a

-- | Chain a source handle to a new destination handle. The destination receives
-- the source's result or re-throws the source's failure; cancelling the
-- destination while it is still pending cancels the source too; the source is
-- observed as cancelled once the destination's cancellation has returned.
chainAsync :: AsyncHandle a -> IO (AsyncHandle a)
chainAsync (AsyncHandle source) =
  AsyncHandle <$> asyncWithUnmask (\unmask -> unmask (wait source) `onException` cancel source)
