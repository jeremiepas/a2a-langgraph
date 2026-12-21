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
-- | The pull source of graph parts that a run stream advances.
--
-- A pull stream has one operation, 'streamNext'. Nothing is produced before a
-- read and no thread runs ahead of the reader, so a consumer that stops reading
-- stops whatever is behind the stream.
module LangGraph.Stream.Source
  ( Stream (..)
  , streamOfList
  , streamTee
  ) where

import Control.Exception (ErrorCall (..), throwIO)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Monad (replicateM)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

-- | A pull stream. 'streamNext' returns the next item, or 'Nothing' once the
-- stream has ended; the end is sticky, so every later read returns 'Nothing'.
newtype Stream a = Stream
  { streamNext :: IO (Maybe a)
  -- ^ Read the next item, or 'Nothing' at the end of the stream.
  }

-- | A stream that yields the items of the list in order, then the end.
streamOfList :: [a] -> IO (Stream a)
streamOfList xs = do
  ref <- newIORef xs
  pure . Stream $ do
    remaining <- readIORef ref
    case remaining of
      [] -> pure Nothing
      (y : ys) -> do
        writeIORef ref ys
        pure (Just y)

-- | Fan a stream out into @n@ independent streams, each receiving every item in
-- order and then the end. A branch that reads first pulls one item from the
-- source and queues it for the others, so the source advances only when a
-- branch asks and only by one item per ask. A count below one raises an
-- 'ErrorCall'.
streamTee :: Int -> Stream a -> IO [Stream a]
streamTee n source
  | n < 1 = throwIO (ErrorCall "streamTee: the branch count must be at least 1")
  | otherwise = do
      lock <- newMVar ()
      queues <- replicateM n (newIORef [])
      pure (map (branch lock queues) queues)
  where
    branch lock queues mine = Stream . withMVar lock $ \() -> do
      pending <- readIORef mine
      case pending of
        (y : ys) -> writeIORef mine ys >> pure (Just y)
        [] -> do
          next <- streamNext source
          case next of
            Nothing -> pure Nothing
            Just y -> do
              mapM_ (enqueue y) (filter (/= mine) queues)
              pure (Just y)
    enqueue :: a -> IORef [a] -> IO ()
    enqueue y q = readIORef q >>= \xs -> writeIORef q (xs ++ [y])
