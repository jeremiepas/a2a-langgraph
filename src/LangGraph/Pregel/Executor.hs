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
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The scoped background executor.
module LangGraph.Pregel.Executor
  ( SubmitFlags (..)
  , withBackgroundExecutor
  , withBackgroundExecutorLimit
  ) where

import Control.Concurrent.Async (cancel)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (SomeException, bracket_, fromException, throwIO, try)
import Control.Monad (forM_, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import LangGraph.Concurrency (AsyncHandle (..), WaitOutcome (..), submitAsync, waitOutcome)
import LangGraph.Errors (LangGraphError (..))
import LangGraph.Types (GraphError (..))

-- | How the executor treats a submitted action when its scope exits.
data SubmitFlags = SubmitFlags
  { -- | Cancel the action when the scope exits.
    cancelOnExit :: Bool
  , -- | Re-raise the failure of the action when the scope exits.
    reraiseOnExit :: Bool
  }
  deriving (Eq, Show)

-- | A submitted action with its type erased: how to cancel it, how to wait for
-- it, and its flags.
data Entry = Entry
  { entryCancel :: IO ()
  , entryWait :: IO (WaitOutcome ())
  , entryFlags :: SubmitFlags
  }

-- | Run a body with a scoped background executor. The body receives a submit
-- function that starts an action in a new task and returns its handle. When the
-- body ends, whether it returns or fails, the executor cancels every task
-- flagged 'cancelOnExit' and waits for every submitted task. If the body
-- returned, it then re-raises the first failure, in submission order, of a task
-- flagged 'reraiseOnExit'; a cancellation, an interrupt and any other bubble-up
-- signal are not failures. If the body failed, its own failure is raised and no
-- second failure is.
withBackgroundExecutor ::
  ((forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)) -> IO b) ->
  IO b
withBackgroundExecutor = withBackgroundExecutorLimit Nothing

-- | Like 'withBackgroundExecutor' with an optional concurrency limit. With
-- @Just n@ no more than @n@ submitted actions run at the same time; the others
-- wait for a free slot, and can be cancelled while they wait. With 'Nothing'
-- there is no limit.
withBackgroundExecutorLimit ::
  Maybe Int ->
  ((forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)) -> IO b) ->
  IO b
withBackgroundExecutorLimit limit body = do
  entries <- newIORef []
  sem <- traverse newQSem limit
  let limited :: forall a. IO a -> IO a
      limited action = case sem of
        Nothing -> action
        Just q -> bracket_ (waitQSem q) (signalQSem q) action
      submit :: forall a. SubmitFlags -> IO a -> IO (AsyncHandle a)
      submit flags action = do
        handle <- submitAsync (limited action)
        let entry =
              Entry
                { entryCancel = cancel (handleAsync handle)
                , entryWait = erase <$> waitOutcome handle
                , entryFlags = flags
                }
        atomicModifyIORef' entries (\es -> (entry : es, ()))
        pure handle
  result <- try (body submit)
  submitted <- reverse <$> readIORef entries
  forM_ submitted $ \e -> when (cancelOnExit (entryFlags e)) (entryCancel e)
  outcomes <- mapM (\e -> (,) (entryFlags e) <$> entryWait e) submitted
  case result of
    Left (e :: SomeException) -> throwIO e
    Right value -> do
      case [err | (flags, Failed err) <- outcomes, reraiseOnExit flags, not (isBubbleUp err)] of
        err : _ -> throwIO err
        [] -> pure value

-- | Forget the result of a wait outcome.
erase :: WaitOutcome a -> WaitOutcome ()
erase (Completed _) = Completed ()
erase Cancelled = Cancelled
erase (Failed e) = Failed e

-- | Whether an exception is an interrupt or another bubble-up signal.
isBubbleUp :: SomeException -> Bool
isBubbleUp e =
  maybe False isInterrupt (fromException e) || maybe False isParentCommand (fromException e)
  where
    isInterrupt (GraphInterrupt _) = True
    isInterrupt _ = False
    isParentCommand (ParentCommand _) = True
    isParentCommand _ = False
