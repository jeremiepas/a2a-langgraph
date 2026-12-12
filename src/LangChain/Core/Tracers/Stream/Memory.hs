-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The memory channel between one writer and one reader.
--
-- An unbounded first-in first-out channel usable when the writer and the reader
-- run in two threads. The reader receives every item sent, in order, then the
-- end; closing is idempotent and a send after the close is ignored without
-- raising. Two writers or two readers are outside the contract.
module LangChain.Core.Tracers.Stream.Memory
  ( MemoryStream
  , newMemoryStream
  , memorySend
  , memoryClose
  , memoryReceive
  , memoryDrain
  ) where

import Control.Concurrent.STM
  ( STM
  , TVar
  , atomically
  , newTVarIO
  , readTVar
  , retry
  , writeTVar
  )
import Data.Foldable (toList)
import Data.Sequence (Seq, ViewL (..), viewl, (|>))
import qualified Data.Sequence as Seq

-- | An unbounded first-in first-out channel that one writer fills and one
-- reader drains; the writer and the reader may run in two threads. The state
-- is the queue of pending items and the closed flag.
newtype MemoryStream a = MemoryStream (TVar (Seq a, Bool))

-- | Create an empty, open channel.
newMemoryStream :: IO (MemoryStream a)
newMemoryStream = MemoryStream <$> newTVarIO (Seq.empty, False)

-- | Append an item. A send after the channel is closed is ignored.
memorySend :: MemoryStream a -> a -> IO ()
memorySend (MemoryStream var) x = atomically $ do
  (q, closed) <- readTVar var
  if closed then pure () else writeTVar var (q |> x, closed)

-- | Close the channel. Closing is idempotent.
memoryClose :: MemoryStream a -> IO ()
memoryClose (MemoryStream var) = atomically $ do
  (q, _) <- readTVar var
  writeTVar var (q, True)

-- | Receive the next item, waiting while the channel is empty and open.
-- Returns 'Nothing' once the channel is closed and every item was received;
-- every later call returns 'Nothing' again.
memoryReceive :: MemoryStream a -> IO (Maybe a)
memoryReceive (MemoryStream var) = atomically (step var)
  where
    step :: TVar (Seq a, Bool) -> STM (Maybe a)
    step v = do
      (q, closed) <- readTVar v
      case viewl q of
        x :< rest -> writeTVar v (rest, closed) >> pure (Just x)
        EmptyL -> if closed then pure Nothing else retry

-- | Take every queued item without waiting. The closed flag is unchanged.
memoryDrain :: MemoryStream a -> IO [a]
memoryDrain (MemoryStream var) = atomically $ do
  (q, closed) <- readTVar var
  writeTVar var (Seq.empty, closed)
  pure (toList q)
