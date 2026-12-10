-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The pull stream: one read returns the next item in 'IO'.
--
-- A pull stream has one operation, 'streamNext', and no other way to advance
-- it. Nothing is produced before a read, and a consumer that stops reading
-- stops the call behind the stream, because the read is the only thing that
-- drives it: no thread runs ahead of the reader.
--
-- This 'Stream' is separate from the engine stream of
-- @a2a-langgraph-streaming@. That one carries typed graph parts; this one
-- carries events or run log patches. They have the same shape (one read, a
-- sticky end), so a caller reads both the same way, but the two changes do not
-- import each other.
module LangChain.Core.Tracers.Stream.Source
  ( Stream (..)
  , streamOfList
  ) where

import Data.IORef (newIORef, readIORef, writeIORef)

-- | A pull stream. 'streamNext' is the only way to advance it: it returns the
-- next item, or 'Nothing' once the stream has ended; the end is sticky, so
-- every later read returns 'Nothing' again.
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
