module LangGraph.Stream.ChannelSpec (spec) where

import Control.Exception (ErrorCall (..), toException, try)
import LangGraph.Stream.Channel
  ( ChannelError (..)
  , ChannelRead (..)
  , ChannelState (..)
  , channelClose
  , channelDrain
  , channelFail
  , channelSubscribe
  , channelName
  , channelPending
  , channelPush
  , channelSetStampSource
  , channelStamp
  , channelState
  , channelTee
  , newChannel
  , newStampCounter
  , StreamChannel
  )
import LangGraph.Stream.Source (Stream (..), streamOfList, streamTee)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A channel of integers.
type StreamChannelInt = StreamChannel Int

-- | A short label of a channel state, since the failed state holds an exception.
label :: ChannelState -> String
label ChannelOpen = "open"
label ChannelClosed = "closed"
label (ChannelFailed e) = "failed:" <> show e

-- | Read a stream until it ends.
drainStream :: Stream a -> IO [a]
drainStream s = streamNext s >>= maybe (pure []) (\x -> (x :) <$> drainStream s)

spec :: Spec
spec = describe "LangGraph.Stream.Channel" $ do
  it "a new channel is open, empty and named" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    st <- channelState ch
    n <- channelPending ch
    (label st, n, channelName ch) `shouldBe` ("open", 0, "values")

  it "a push before a subscriber exists is dropped" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelPush ch 1
    channelPush ch 2
    channelPending ch >>= (`shouldBe` 0)

  it "a push before subscription is dropped" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelPush ch 1
    channelPush ch 2
    pull <- channelSubscribe ch
    channelPush ch 3
    pull >>= (`shouldBe` ChannelItem 3)
    pull >>= (`shouldBe` ChannelEmpty)

  it "a drained item is not retained" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    _ <- channelSubscribe ch
    channelPush ch 1
    _ <- channelDrain ch
    channelPending ch >>= (`shouldBe` 0)

  it "consuming empties the queue" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    pull <- channelSubscribe ch
    channelPush ch 1
    channelPush ch 2
    channelPending ch >>= (`shouldBe` 2)
    pull >>= (`shouldBe` ChannelItem 1)
    channelPending ch >>= (`shouldBe` 1)
    pull >>= (`shouldBe` ChannelItem 2)
    channelPending ch >>= (`shouldBe` 0)

  it "a second subscription raises an error naming the channel" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    _ <- channelSubscribe ch
    r <- try (channelSubscribe ch)
    case r of
      Left e -> e `shouldBe` ChannelAlreadySubscribed "values"
      Right _ -> expectationFailure "second subscription succeeded"

  it "a closed channel ends after its queue" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    pull <- channelSubscribe ch
    channelPush ch 1
    channelClose ch
    pull >>= (`shouldBe` ChannelItem 1)
    pull >>= (`shouldBe` ChannelEnded)

  it "a failed channel delivers queued items then raises" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    pull <- channelSubscribe ch
    mapM_ (channelPush ch) [1, 2, 3]
    channelFail ch (toException (ErrorCall "late error"))
    a <- pull
    b <- pull
    c <- pull
    [a, b, c] `shouldBe` map ChannelItem [1, 2, 3]
    r <- try pull
    case r of
      Left (ErrorCall m) -> m `shouldBe` "late error"
      Right _ -> expectationFailure "no error raised"

  it "fan-out gives every branch the whole stream" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    branches <- channelTee 2 ch
    mapM_ (channelPush ch) [0, 1, 2]
    mapM drainStream branches >>= (`shouldBe` [[0, 1, 2], [0, 1, 2]])

  it "a fan-out of zero fails" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    r <- try (channelTee 0 ch)
    case r of
      Left (ErrorCall _) -> pure ()
      Right _ -> expectationFailure "fan-out of 0 succeeded"
    -- the failed call leaves the channel unsubscribed
    _ <- channelSubscribe ch
    pure ()

  it "streamTee of a plain stream gives every branch the whole stream" $ do
    src <- streamOfList [0, 1, 2 :: Int]
    branches <- streamTee 2 src
    mapM drainStream branches >>= (`shouldBe` [[0, 1, 2], [0, 1, 2]])

  it "streamTee of zero branches fails" $ do
    src <- streamOfList [0 :: Int]
    r <- try (streamTee 0 src)
    case r of
      Left (ErrorCall _) -> pure ()
      Right _ -> expectationFailure "fan-out of 0 succeeded"

  it "a closed channel reports the closed state" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelClose ch
    st <- channelState ch
    label st `shouldBe` "closed"

  it "a failed channel reports its error" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelFail ch (toException (ErrorCall "late error"))
    st <- channelState ch
    label st `shouldBe` "failed:late error"

  it "a push after close raises" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelClose ch
    r <- try (channelPush ch 1)
    r `shouldBe` Left (ChannelPushAfterEnd "values")

  it "a push after fail raises" $ do
    ch <- newChannel "updates" :: IO (StreamChannelInt)
    channelFail ch (toException (ErrorCall "boom"))
    r <- try (channelPush ch 1)
    r `shouldBe` Left (ChannelPushAfterEnd "updates")

  it "four pushes across two channels get four distinct increasing stamps" $ do
    counter <- newStampCounter
    a <- newChannel "a" :: IO (StreamChannelInt)
    b <- newChannel "b" :: IO (StreamChannelInt)
    channelSetStampSource a counter
    channelSetStampSource b counter
    _ <- channelSubscribe a
    channelPush a 1
    s1 <- channelStamp a
    channelPush b 2
    s2 <- channelStamp b
    channelPush a 3
    s3 <- channelStamp a
    channelPush b 4
    s4 <- channelStamp b
    let stamps = [s1, s2, s3, s4]
    stamps `shouldBe` [1, 2, 3, 4]

  it "a channel with no mux gets stamp 0" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelStamp ch >>= (`shouldBe` 0)
    _ <- channelSubscribe ch
    channelPush ch 1
    channelStamp ch >>= (`shouldBe` 0)

  it "the first end wins" $ do
    ch <- newChannel "values" :: IO (StreamChannelInt)
    channelClose ch
    channelFail ch (toException (ErrorCall "late"))
    channelClose ch
    st <- channelState ch
    label st `shouldBe` "closed"
