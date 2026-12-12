-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The iterator helpers of the stream path.
--
-- Holds the pull stream 'Stream' that the event stream reads, and the two
-- batching helpers 'batchIterate' and 'batchStream', which cut an iterable into
-- lists of a requested size; they follow 'batch_iterate' of
-- 'langchain_core/utils/iter.py'. The 'Stream' is the stand-in for
-- 'LangChain.Core.Tracers.Stream.Source.Stream', which is not written yet in
-- this change; the error a non-positive batch size raises lives in
-- 'LangChain.Core.Runnables.Config'.
module LangChain.Core.Runnables.Iter
  ( -- * The pull stream
    Stream (..)
  , streamOfList
  , -- * The batching
    batchIterate
  , batchStream
  ) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import LangChain.Core.Runnables.Config (Error (..))

-- | A pull stream. 'streamNext' is the only way to advance it: it returns the
-- next item, or 'Nothing' once the stream has ended; the end is sticky, so
-- every later read returns 'Nothing' again.
--
-- This 'Stream' is the stand-in for 'LangChain.Core.Tracers.Stream.Source.Stream':
-- that module is not written yet, and the event stream of the log path needs
-- the same shape (one read, a sticky end), so a caller reads both the same way.
newtype Stream a = Stream
  { -- | Read the next item, or 'Nothing' at the end of the stream.
    streamNext :: IO (Maybe a)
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

-- | Cut a list into consecutive batches of 'size' elements, the last one
-- holding the remainder.
--
-- This is the block cut of 'batch_iterate' in 'langchain_core/utils/iter.py',
-- to be called only with a positive size.
batchCut :: Int -> [a] -> [[a]]
batchCut size xs = go xs
  where
    go [] = []
    go ys = take size ys : go (drop size ys)

-- | Cut a list into batches of the given size.
--
-- A size of 'Nothing' gives one batch holding the whole list, or no batch when
-- the list is empty; a size of zero or less fails with
-- 'Batch size must be a positive integer, got <size>.'; otherwise the list is
-- cut into consecutive batches of 'size' elements, the last one holding the
-- remainder.
batchIterate :: Maybe Int -> [a] -> Either Error [[a]]
batchIterate size xs = case size of
  Nothing ->
    if null xs then Right [] else Right [xs]
  Just n
    | n <= 0 -> Left (Error $ "Batch size must be a positive integer, got " <> T.show n <> ".")
  Just n -> Right (batchCut n xs)

-- | Batch a stream into lists of the given size.
--
-- A size of 'Nothing' gives one batch holding every item of the stream; a size
-- of zero or less fails with 'Batch size must be a positive integer, got
-- <size>.' on the first read, because a stream cannot fail before it is read;
-- otherwise the stream is read in batches of 'size' elements, the last one
-- holding the remainder.
batchStream :: Maybe Int -> Stream a -> Stream [a]
batchStream size stream = Stream (nextBatch [])
  where
    nextBatch acc = do
      case size of
        Just n
          | n <= 0 -> error ("Batch size must be a positive integer, got " ++ show n ++ ".")
        _ -> readBatch acc
    readBatch acc = do
      item <- streamNext stream
      case item of
        Just x ->
          let acc' = acc ++ [x]
          in case size of
            Nothing -> readBatch acc'
            Just n -> if length acc' == n then pure (Just acc') else readBatch acc'
        Nothing -> case acc of
          [] -> pure Nothing
          b -> pure (Just b)
