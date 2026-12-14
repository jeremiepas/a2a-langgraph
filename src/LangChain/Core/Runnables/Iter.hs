-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The iterator helpers of the stream path.
--
-- Holds the tee that splits one source into several peers ('tee', 'peer' and
-- 'closeTee'), the two batching helpers 'batchIterate' and 'batchStream', which
-- cut an iterable into lists of a requested size, and the small stream helpers
-- the runnable layer uses. They follow @batch_iterate@ and the @Tee@ of
-- @langchain_core/utils/iter.py@. The pull stream is the
-- 'LangChain.Core.Tracers.Stream.Source.Stream' of the event-stream layer,
-- re-exported here, so the runnable layer and the event stream read the same
-- stream type. A non-positive batch size fails with 'BatchSize'.
module LangChain.Core.Runnables.Iter
  ( -- * The pull stream
    Stream (..)
  , streamOfList
  , streamToList
  , mapStream
  , emptyStream
  , -- * The tee
    TeeSource (..)
  , teeSourceOfList
  , Tee (..)
  , TeeState (..)
  , tee
  , peer
  , closeTee
  , -- * The batching
    batchIterate
  , batchStream
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.IORef (newIORef, readIORef, writeIORef)
import Control.Exception (throwIO)
import LangChain.Core.Runnables.Types (RunnablesError (..))
import LangChain.Core.Tracers.Stream.Source (Stream (..), streamOfList)

-- | Read every item of a stream, in order, until its end.
streamToList :: Stream a -> IO [a]
streamToList source = go []
  where
    go acc = do
      item <- streamNext source
      case item of
        Nothing -> pure (reverse acc)
        Just x -> go (x : acc)

-- | Apply a function to every item of a stream. Each read of the result reads
-- one item of the source.
mapStream :: (a -> b) -> Stream a -> Stream b
mapStream function source = Stream (fmap function <$> streamNext source)

-- | The stream that ends at once.
emptyStream :: Stream a
emptyStream = Stream (pure Nothing)

-- | The source of a @Tee@: a pull stream plus the action that closes it.
--
-- A tee reads from one source and buffers every item it reads until all the
-- peers have yielded it; when the last peer is closed or exhausted the source
-- is closed, so the underlying iterator and any resource it holds are released.
-- A source built from a list has nothing to release, so its close is a no-op.
data TeeSource a = TeeSource
  { -- | Read the next item, or 'Nothing' once the source has ended.
    teeSourceNext :: IO (Maybe a)
  , -- | Close the source.
    teeSourceClose :: IO ()
  }

-- | A closeable source that yields the items of the list in order.
--
-- The close is a no-op, because a list holds no resource to release.
teeSourceOfList :: [a] -> IO (TeeSource a)
teeSourceOfList xs = do
  ref <- newIORef xs
  pure TeeSource
    { teeSourceNext = do
        remaining <- readIORef ref
        case remaining of
          [] -> pure Nothing
          (y : ys) -> do
            writeIORef ref ys
            pure (Just y)
      , teeSourceClose = pure ()
    }

-- | The shared state of a @Tee@, guarded by one 'MVar'.
--
-- Holds the source and one buffer per peer; an item is buffered in every peer's
-- buffer until the least advanced peer has yielded it.
data TeeState a = TeeState
  { -- | The source, or 'Nothing' once it has been closed.
    tsSource :: Maybe (TeeSource a)
  , -- | One buffer per peer, in the order the peers were created.
    tsBuffers :: [[a]]
  , -- | Whether each peer is still active; a peer becomes inactive once it is
    -- exhausted or closed.
    tsActive :: [Bool]
  }

-- | A tee: @n@ peers that each yield the same items from one shared source.
--
-- The peers read lazily and share the items of the source in the same order:
-- an item is buffered until the least advanced peer has yielded it, so the
-- peers may advance independently. The source is closed when the last peer is
-- closed or exhausted.
data Tee a = Tee
  { -- | The shared state of the tee, guarded by one 'MVar'.
    teeState :: MVar (TeeState a)
  }

-- | Split a source into @n@ peers.
--
-- Each peer yields the same items as the source, in the same order, and reads
-- lazily: an item is buffered in every peer until the least advanced peer has
-- yielded it. The source is closed when the last peer is closed or exhausted.
tee :: Int -> TeeSource a -> IO (Tee a)
tee n source = do
  state <- newMVar
    (TeeState
      { tsSource = Just source
      , tsBuffers = replicate n []
      , tsActive = replicate n True
      })
  pure (Tee state)

-- | The @i@-th peer of a @Tee@, as a stream.
--
-- The peer yields the items of the source in order; it buffers an item until
-- it has yielded it as well, so a peer that lags behind the others still sees
-- every item.
peer :: Tee a -> Int -> Stream a
peer tee' i = Stream (peerNext tee' i)

-- | Close every peer of a @Tee@.
--
-- Closing the tee closes the source as well, because the last peer is then
-- closed, so the underlying iterator is released.
closeTee :: Tee a -> IO ()
closeTee tee' = modifyMVar (teeState tee') $ \state -> do
  let active' = replicate (length (tsActive state)) False
  case tsSource state of
    Nothing -> pure (TeeState Nothing (tsBuffers state) active', ())
    Just s -> do
      teeSourceClose s
      pure (TeeState Nothing (tsBuffers state) active', ())

-- | Read the next item of the @i@-th peer of the tee.
--
-- The read happens under the 'MVar' of the tee, so at most one peer reads the
-- source at a time; the item is buffered in every peer before any of them
-- yields it.
peerNext :: Tee a -> Int -> IO (Maybe a)
peerNext tee' i = modifyMVar (teeState tee') $ \state ->
  case (elementAt i (tsActive state), elementAt i (tsBuffers state)) of
    (Just True, Just (first : rest)) ->
      pure (state {tsBuffers = setI (tsBuffers state) i rest}, Just first)
    (Just True, Just []) -> do
      item <- readSource (tsSource state)
      case item of
        Just x ->
          let buffers' =
                [ if j /= i && active then buffer ++ [x] else buffer
                | (j, buffer, active) <- zip3 [0 ..] (tsBuffers state) (tsActive state)
                ]
           in pure (state {tsBuffers = buffers'}, Just x)
        Nothing -> do
          active' <- endPeer (tsSource state) (tsActive state) i
          pure (state {tsActive = active'}, Nothing)
    _ -> pure (state, Nothing)

-- | The @i@-th element of a list, when there is one.
elementAt :: Int -> [a] -> Maybe a
elementAt i xs
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      (x : _) -> Just x
      [] -> Nothing

-- | Read the next item of the source, or 'Nothing' once the source is closed
-- or exhausted.
readSource :: Maybe (TeeSource a) -> IO (Maybe a)
readSource Nothing = pure Nothing
readSource (Just source) = teeSourceNext source

-- | Mark the @i@-th peer inactive and close the source when it is the last
-- active peer.
endPeer :: Maybe (TeeSource a) -> [Bool] -> Int -> IO ([Bool])
endPeer source active i = do
  let active' = setI active i False
  if all (== False) active'
    then case source of
      Nothing -> pure active'
      Just s -> do
        teeSourceClose s
        pure active'
    else pure active'

-- | Replace the @i@-th element of a list.
setI :: [a] -> Int -> a -> [a]
setI xs i x = take i xs ++ [x] ++ drop (i + 1) xs

-- | Cut a list into consecutive batches of @size@ elements, the last one
-- holding the remainder.
--
-- This is the block cut of @batch_iterate@ in 'langchain_core/utils/iter.py',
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
-- cut into consecutive batches of @size@ elements, the last one holding the
-- remainder.
batchIterate :: Maybe Int -> [a] -> Either RunnablesError [[a]]
batchIterate size xs = case size of
  Nothing ->
    if null xs then Right [] else Right [xs]
  Just n
    | n <= 0 -> Left (BatchSize n)
  Just n -> Right (batchCut n xs)

-- | Batch a stream into lists of the given size.
--
-- A size of 'Nothing' gives one batch holding every item of the stream; a size
-- of zero or less raises 'BatchSize' on the first read, because a stream
-- cannot fail before it is read;
-- otherwise the stream is read in batches of @size@ elements, the last one
-- holding the remainder.
batchStream :: Maybe Int -> Stream a -> Stream [a]
batchStream size stream = Stream (nextBatch [])
  where
    nextBatch acc = do
      case size of
        Just n
          | n <= 0 -> throwIO (BatchSize n)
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
