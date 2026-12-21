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
  , newChannel
  , channelName
  , channelState
  , channelPending
  , channelPush
  , channelSubscribe
  , channelDrain
  , channelClose
  , channelFail
  ) where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , newTVarIO
  , readTVar
  , readTVarIO
  , throwSTM
  , writeTVar
  )
import Control.Exception (Exception, SomeException)
import Data.Foldable (toList)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)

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

-- | A misuse of a channel.
newtype ChannelError
  = -- | A push onto a closed or failed channel; the field is the channel name.
    ChannelPushAfterEnd Text
  deriving stock (Eq, Show)

instance Exception ChannelError

-- | A single-consumer channel of items of type @a@.
data StreamChannel a = StreamChannel
  { scName :: Text
  , scState :: TVar ChannelState
  , scQueue :: TVar (Seq a)
  , scSubscribed :: TVar Bool
  }

-- | Create an open, empty channel with no subscriber.
newChannel :: Text -> IO (StreamChannel a)
newChannel name =
  StreamChannel name
    <$> newTVarIO ChannelOpen
    <*> newTVarIO Seq.empty
    <*> newTVarIO False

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
      subscribed <- readTVar (scSubscribed ch)
      if subscribed
        then readTVar (scQueue ch) >>= writeTVar (scQueue ch) . (|> x)
        else pure ()
    _ -> throwSTM (ChannelPushAfterEnd (scName ch))

-- | Register the subscriber. From now on pushed items are queued for it; items
-- pushed earlier stay dropped.
channelSubscribe :: StreamChannel a -> IO ()
channelSubscribe ch = atomically $ writeTVar (scSubscribed ch) True

-- | Take every queued item without waiting, in push order, and leave the queue
-- empty so that consumed items are not retained.
channelDrain :: StreamChannel a -> IO [a]
channelDrain ch = atomically $ do
  q <- readTVar (scQueue ch)
  writeTVar (scQueue ch) Seq.empty
  pure (toList q)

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
