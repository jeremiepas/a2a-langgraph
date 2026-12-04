module LangGraph.Checkpoint.Serde.EventHooksSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import LangGraph.Checkpoint.Serde.EventHooks
  ( SerdeEvent (..)
  , SerdeEventKind (..)
  , emitSerdeEvent
  , registerSerdeEventListener
  , serdeEventListenerCount
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | The test helper that observes how many listeners the registry holds.
registeredListenerCount :: IO Int
registeredListenerCount = serdeEventListenerCount

-- | The tests of the listener registry.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Serde.EventHooks" $ do
  describe "registerSerdeEventListener" $ do
    it "adds a listener until its unregister action runs" $ do
      before <- registeredListenerCount
      unregister <- registerSerdeEventListener (\_ -> pure ())
      during <- registeredListenerCount
      during `shouldBe` before + 1
      unregister
      after <- registeredListenerCount
      after `shouldBe` before

    it "keeps the other listeners when one of them unregisters" $ do
      before <- registeredListenerCount
      unregisterFirst <- registerSerdeEventListener (\_ -> pure ())
      unregisterSecond <- registerSerdeEventListener (\_ -> pure ())
      registeredListenerCount `shouldReturn` (before + 2)
      unregisterFirst
      registeredListenerCount `shouldReturn` (before + 1)
      unregisterSecond
      registeredListenerCount `shouldReturn` before

  describe "emitSerdeEvent" $ do
    it "delivers an event to every registered listener in order" $ do
      firstEvents <- newIORef []
      secondEvents <- newIORef []
      unregisterFirst <-
        registerSerdeEventListener $ \event ->
          modifyIORef' firstEvents (<> [event])
      unregisterSecond <-
        registerSerdeEventListener $ \event ->
          modifyIORef' secondEvents (<> [event])
      let event = SerdeEvent TypeBlocked "tests" "Other" Nothing
      emitSerdeEvent event
      readIORef firstEvents `shouldReturn` [event]
      readIORef secondEvents `shouldReturn` [event]
      unregisterFirst
      unregisterSecond

    it "stops delivering events after the listener unregisters" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let event = SerdeEvent TypeBlocked "tests" "Other" Nothing
      emitSerdeEvent event
      readIORef events `shouldReturn` [event]
      unregister
      emitSerdeEvent event
      readIORef events `shouldReturn` [event]
