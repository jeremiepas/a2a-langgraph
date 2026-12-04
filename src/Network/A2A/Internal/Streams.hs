-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The registry of the subscribers of the events of a task.
module Network.A2A.Internal.Streams
  ( -- * The registry
    Streams
  , newStreams

    -- * Subscribers
  , Subscriber (subscriberEvents, subscriberStop)
  , subscribe
  , nextEvent
  , unsubscribe
  , close

    -- * Publishing
  , publish
  ) where

import Control.Concurrent.STM
  ( TChan
  , TVar
  , atomically
  , check
  , modifyTVar'
  , newTChan
  , newTVar
  , newTVarIO
  , orElse
  , readTChan
  , readTVar
  , writeTChan
  , writeTVar
  )
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Network.A2A.Types (StreamResponse)

-- | One subscriber of the events of a task: a number that tells it apart from the other subscribers,
-- the channel that receives its events, the action that leaves the registry and the flag that marks
-- the end of the stream.
data Subscriber = Subscriber
  { subscriberId :: Int
  -- ^ The number that tells the subscriber apart from the other subscribers of the task.
  , subscriberEvents :: TChan StreamResponse
  -- ^ The events still to read, in the order they were published.
  , subscriberStop :: IO ()
  -- ^ Leave the registry, waking a reader that waits on the channel.
  , subscriberClosed :: TVar Bool
  -- ^ Whether the stream is over; set by 'close' and by 'unsubscribe'.
  }

-- | The subscribers of every task, each subscriber receiving every event of its task in the order
-- the events were published.
data Streams = Streams
  { streamsNextId :: TVar Int
  -- ^ The number the next subscriber takes.
  , streamsByTask :: TVar (Map Text [Subscriber])
  -- ^ The subscribers of each task, in the order they subscribed.
  }

-- | An empty registry.
newStreams :: IO Streams
newStreams = Streams <$> newTVarIO 0 <*> newTVarIO Map.empty

-- | Subscribe to the events of a task. Every subscriber receives every event published after it
-- subscribed, in publication order, until the stream is closed or the subscriber leaves.
subscribe :: Streams -> Text -> IO Subscriber
subscribe streams taskIdValue = atomically $ do
  next <- readTVar (streamsNextId streams)
  writeTVar (streamsNextId streams) (next + 1)
  events <- newTChan
  closed <- newTVar False
  let subscriber = Subscriber next events (stopSubscriber streams taskIdValue next closed) closed
      add = Map.insertWith (\new old -> old <> new) taskIdValue [subscriber]
  modifyTVar' (streamsByTask streams) add
  pure subscriber

-- | Remove one subscriber from the registry and wake a reader that waits on its channel.
stopSubscriber :: Streams -> Text -> Int -> TVar Bool -> IO ()
stopSubscriber streams taskIdValue identifier closed = atomically $ do
  writeTVar closed True
  let remove = Map.update (nonEmpty . filter ((/= identifier) . subscriberId)) taskIdValue
  modifyTVar' (streamsByTask streams) remove
  where
    nonEmpty [] = Nothing
    nonEmpty subscribers = Just subscribers

-- | The next event of a subscriber: 'Nothing' once the stream is closed. The events already
-- published are returned first, in publication order.
nextEvent :: Subscriber -> IO (Maybe StreamResponse)
nextEvent subscriber =
  atomically $
    (Just <$> readTChan (subscriberEvents subscriber))
      `orElse` do
        ended <- readTVar (subscriberClosed subscriber)
        check ended
        pure Nothing

-- | Publish one event to every subscriber of a task, in the order they subscribed. A task with no
-- subscriber ignores the event.
publish :: Streams -> Text -> StreamResponse -> IO ()
publish streams taskIdValue event = atomically $ do
  subscribers <- Map.findWithDefault [] taskIdValue <$> readTVar (streamsByTask streams)
  mapM_ (\subscriber -> writeTChan (subscriberEvents subscriber) event) subscribers

-- | Stop one subscriber without touching the other subscribers of its task. A reader that waits on
-- its channel wakes up and reads 'Nothing'.
unsubscribe :: Subscriber -> IO ()
unsubscribe = subscriberStop

-- | End the stream of every subscriber of a task. The events already published stay in the channels,
-- and the end of the stream follows them.
close :: Streams -> Text -> IO ()
close streams taskIdValue = atomically $ do
  subscribers <- Map.findWithDefault [] taskIdValue <$> readTVar (streamsByTask streams)
  modifyTVar' (streamsByTask streams) (Map.delete taskIdValue)
  mapM_ (\subscriber -> writeTVar (subscriberClosed subscriber) True) subscribers
