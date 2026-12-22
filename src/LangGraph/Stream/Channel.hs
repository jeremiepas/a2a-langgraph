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
-- | The single-consumer stream channel that drains as it is consumed.
--
-- A channel holds items only for its subscriber: an item pushed before a
-- subscriber exists is dropped, and a consumed item is not retained.
module LangGraph.Stream.Channel
  ( StreamChannel
  , ChannelState (..)
  , ChannelError (..)
  , ChannelRead (..)
  , newChannel
  , channelName
  , channelState
  , channelPending
  , channelPush
  , channelStamp
  , channelSetStampSource
  , newStampCounter
  , channelSubscribe
  , channelSubscribeStamped
  , channelUnsubscribe
  , channelTee
  , channelDrain
  , channelClose
  , channelFail
  ) where

import Control.Concurrent.STM
  ( STM
  , TVar
  , atomically
  , newTVarIO
  , readTVar
  , readTVarIO
  , throwSTM
  , writeTVar
  )
import Control.Exception (ErrorCall (..), Exception, SomeException, throwIO)
import Data.Foldable (toList)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import LangGraph.Stream.Source (Stream (..), streamTee)

-- | The lifecycle of a channel: it is open until it is closed or failed, and
-- it never leaves a closed or failed state.
data ChannelState
  = -- | Items may still be pushed.
    ChannelOpen
  | -- | The channel ended normally; its stream ends once the queue is empty.
    ChannelClosed
  | -- | The channel failed; its stream raises the error once the queue is empty.
    ChannelFailed SomeException
  deriving stock (Show)

-- | The result of one pull by the subscriber.
data ChannelRead a
  = -- | The oldest queued item.
    ChannelItem a
  | -- | Nothing is queued yet and the channel is still open.
    ChannelEmpty
  | -- | Nothing is queued and the channel was closed.
    ChannelEnded
  deriving stock (Eq, Show)

-- | A misuse of a channel.
data ChannelError
  = -- | A push onto a closed or failed channel; the field is the channel name.
    ChannelPushAfterEnd Text
  | -- | A second subscription; the field is the channel name.
    ChannelAlreadySubscribed Text
  deriving stock (Eq, Show)

instance Exception ChannelError

-- | A single-consumer channel of items of type @a@.
data StreamChannel a = StreamChannel
  { scName :: Text
  , scState :: TVar ChannelState
  , scQueue :: TVar (Seq (Int, a))
  , scSubscribed :: TVar Bool
  , scStampSource :: TVar (Maybe (STM Int))
  , scStamp :: TVar Int
  }

-- | Create an open, empty channel with no subscriber and no owning mux.
newChannel :: Text -> IO (StreamChannel a)
newChannel name =
  StreamChannel name
    <$> newTVarIO ChannelOpen
    <*> newTVarIO Seq.empty
    <*> newTVarIO False
    <*> newTVarIO Nothing
    <*> newTVarIO 0

-- | Create a monotonic stamp counter, as an owning mux does: every run of the
-- returned action yields the next integer, starting at 1.
newStampCounter :: IO (STM Int)
newStampCounter = do
  counter <- newTVarIO 0
  pure $ do
    n <- readTVar counter
    let n' = n + 1
    writeTVar counter n'
    pure n'

-- | Attach the stamp source of the owning mux. From now on every accepted push
-- takes a stamp from it.
channelSetStampSource :: StreamChannel a -> STM Int -> IO ()
channelSetStampSource ch src = atomically (writeTVar (scStampSource ch) (Just src))

-- | The stamp of the most recent push, assigned by the owning mux, so stamps
-- increase strictly across all channels of one mux. It is @0@ for a channel
-- with no mux or with no push yet.
channelStamp :: StreamChannel a -> IO Int
channelStamp = readTVarIO . scStamp

-- | The name the channel was created with.
channelName :: StreamChannel a -> Text
channelName = scName

-- | The current state of the channel.
channelState :: StreamChannel a -> IO ChannelState
channelState = readTVarIO . scState

-- | The number of items queued for the subscriber.
channelPending :: StreamChannel a -> IO Int
channelPending ch = Seq.length <$> readTVarIO (scQueue ch)

-- | Push an item. The item is queued when a subscriber exists and dropped
-- otherwise. Pushing onto a closed or failed channel raises
-- 'ChannelPushAfterEnd'.
channelPush :: StreamChannel a -> a -> IO ()
channelPush ch x = atomically $ do
  st <- readTVar (scState ch)
  case st of
    ChannelOpen -> do
      src <- readTVar (scStampSource ch)
      mapM_ (\next -> next >>= writeTVar (scStamp ch)) src
      stamp <- readTVar (scStamp ch)
      subscribed <- readTVar (scSubscribed ch)
      if subscribed
        then readTVar (scQueue ch) >>= writeTVar (scQueue ch) . (|> (stamp, x))
        else pure ()
    _ -> throwSTM (ChannelPushAfterEnd (scName ch))

-- | Register the one subscriber and return its pull action. From now on pushed
-- items are queued for it; items pushed earlier stay dropped. Each pull removes
-- the oldest queued item, so a consumed item is not retained. Once the queue is
-- empty, a pull reports 'ChannelEmpty' while the channel is open, 'ChannelEnded'
-- after a close, and raises the error of a failed channel. A second
-- subscription raises 'ChannelAlreadySubscribed'.
channelSubscribe :: StreamChannel a -> IO (IO (ChannelRead a))
channelSubscribe ch = do
  pull <- channelSubscribeStamped ch
  pure $ do
    r <- pull
    pure $ case r of
      ChannelItem (_, x) -> ChannelItem x
      ChannelEmpty -> ChannelEmpty
      ChannelEnded -> ChannelEnded

-- | Release the subscription: the subscriber is forgotten, its queued items are
-- discarded, and the channel can be subscribed again. Items pushed afterwards
-- are dropped until a new subscriber exists.
channelUnsubscribe :: StreamChannel a -> IO ()
channelUnsubscribe ch = atomically $ do
  writeTVar (scSubscribed ch) False
  writeTVar (scQueue ch) Seq.empty

-- | Like 'channelSubscribe', but each pulled item carries the stamp its push
-- took from the owning mux, so a consumer of several channels can merge them
-- in arrival order. The stamp is @0@ on a channel with no mux.
channelSubscribeStamped :: StreamChannel a -> IO (IO (ChannelRead (Int, a)))
channelSubscribeStamped ch = do
  atomically $ do
    subscribed <- readTVar (scSubscribed ch)
    if subscribed
      then throwSTM (ChannelAlreadySubscribed (scName ch))
      else writeTVar (scSubscribed ch) True
  pure (atomically pull)
  where
    pull = do
      q <- readTVar (scQueue ch)
      case Seq.viewl q of
        x Seq.:< rest -> writeTVar (scQueue ch) rest >> pure (ChannelItem x)
        Seq.EmptyL -> do
          st <- readTVar (scState ch)
          case st of
            ChannelOpen -> pure ChannelEmpty
            ChannelClosed -> pure ChannelEnded
            ChannelFailed e -> throwSTM e

-- | Fan the channel out into @n@ independent streams, each receiving every item
-- in push order. The call subscribes the channel, so it raises
-- 'ChannelAlreadySubscribed' when a subscriber exists, and only items pushed
-- afterwards are seen. A read yields 'Nothing' when no item is queued; a later
-- read may yield items pushed since. A count below one raises an 'ErrorCall'
-- before any subscription is made.
channelTee :: Int -> StreamChannel a -> IO [Stream a]
channelTee n ch
  | n < 1 = throwIO (ErrorCall "channelTee: the branch count must be at least 1")
  | otherwise = do
      pull <- channelSubscribe ch
      streamTee n . Stream $ do
        r <- pull
        pure $ case r of
          ChannelItem x -> Just x
          _ -> Nothing

-- | Take every queued item without waiting, in push order, and leave the queue
-- empty so that consumed items are not retained.
channelDrain :: StreamChannel a -> IO [a]
channelDrain ch = atomically $ do
  q <- readTVar (scQueue ch)
  writeTVar (scQueue ch) Seq.empty
  pure (map snd (toList q))

-- | End the channel normally. Closing an ended channel leaves it as it is.
channelClose :: StreamChannel a -> IO ()
channelClose ch = atomically $ do
  st <- readTVar (scState ch)
  case st of
    ChannelOpen -> writeTVar (scState ch) ChannelClosed
    _ -> pure ()

-- | Fail the channel with an error. Failing an ended channel leaves it as it is.
channelFail :: StreamChannel a -> SomeException -> IO ()
channelFail ch err = atomically $ do
  st <- readTVar (scState ch)
  case st of
    ChannelOpen -> writeTVar (scState ch) (ChannelFailed err)
    _ -> pure ()
