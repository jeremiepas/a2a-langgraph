module LangGraph.Checkpoint.Serde.EventHooksSpec (spec) where

import qualified Data.ByteString.Char8 as ByteString8
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , defaultSerdeConfig
  , dumpsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.EventHooks
  ( Serde (..)
  , SerdeEvent (..)
  , SerdeEventKind (..)
  , emitSerdeEvent
  , loadsTypedIO
  , methodBlockedEvent
  , refuseSerdeMethod
  , registerSerdeEventListener
  , serdeEventListenerCount
  , serdeMethodAllowed
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | A caller-declared type whose tag names a module and a type.
newtype Other = Other Int
  deriving stock (Eq, Show)

-- | The tag of 'Other'.
otherTag :: TypeTag
otherTag = TypeTag "tests.Other"

-- | The serializer declaration of 'Other', with a raw payload pair.
instance SerdeType Other where
  serdeTag _ = otherTag
  serdeEncode (Other number) = ByteString8.pack (show number)
  serdeDecode bytes =
    case reads (ByteString8.unpack bytes) of
      [(number, "")] -> Right (Other number)
      _ -> Left "invalid Other"

-- | A declared type that reaches 'Other' through its field tags.
newtype Wrapper = Wrapper Other
  deriving stock (Eq, Show)

-- | The tag of 'Wrapper'.
wrapperTag :: TypeTag
wrapperTag = TypeTag "tests.Wrapper"

-- | The serializer declaration of 'Wrapper'. Its tag set names 'Other' even
-- though the graph allowlist may omit it.
instance SerdeType Wrapper where
  serdeTag _ = wrapperTag
  serdeTags _ = Set.fromList [wrapperTag, otherTag]
  serdeEncode (Wrapper other) = serdeEncode other
  serdeDecode bytes = Wrapper <$> serdeDecode bytes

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

  describe "loadsTypedIO" $ do
    it "emits one blocked-type event for a tag outside the allowlist" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      result <-
        ( loadsTypedIO
            (Serde defaultSerdeConfig emitSerdeEvent)
            (dumpsTyped (Other 7))
            :: IO (Either SerdeError Other)
        )
      result `shouldBe` Left (BlockedType otherTag)
      readIORef events
        `shouldReturn` [SerdeEvent TypeBlocked "tests" "Other" Nothing]
      unregister

    it "emits no event for a tag in the allowlist" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let config = withAllowedTags (Set.singleton otherTag) defaultSerdeConfig
      result <-
        ( loadsTypedIO
            (Serde config emitSerdeEvent)
            (dumpsTyped (Other 7))
            :: IO (Either SerdeError Other)
        )
      result `shouldBe` Right (Other 7)
      readIORef events `shouldReturn` []
      unregister

    it "isolates a throwing listener and continues with the remaining listeners" $ do
      events <- newIORef []
      unregisterThrowing <-
        registerSerdeEventListener $ \_ ->
          ioError (userError "listener failure")
      unregisterRecording <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      result <-
        ( loadsTypedIO
            (Serde defaultSerdeConfig emitSerdeEvent)
            (dumpsTyped (Other 7))
            :: IO (Either SerdeError Other)
        )
      result `shouldBe` Left (BlockedType otherTag)
      readIORef events
        `shouldReturn` [SerdeEvent TypeBlocked "tests" "Other" Nothing]
      unregisterThrowing
      unregisterRecording

    it "emits an unregistered-type event for a declared field tag outside the allowlist" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let config = withAllowedTags (Set.singleton wrapperTag) defaultSerdeConfig
      result <-
        ( loadsTypedIO
            (Serde config emitSerdeEvent)
            (dumpsTyped (Other 7))
            :: IO (Either SerdeError Wrapper)
        )
      result `shouldBe` Left (BlockedType otherTag)
      readIORef events
        `shouldReturn` [SerdeEvent TypeUnregistered "tests" "Other" Nothing]
      unregister

    it "emits an unregistered-type event for a declared tag outside a graph allowlist" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let config = withAllowedTags (Set.singleton wrapperTag) defaultSerdeConfig
      result <-
        ( loadsTypedIO
            (Serde config emitSerdeEvent)
            (dumpsTyped (Other 7))
            :: IO (Either SerdeError Other)
        )
      result `shouldBe` Left (BlockedType otherTag)
      readIORef events
        `shouldReturn` [SerdeEvent TypeUnregistered "tests" "Other" Nothing]
      unregister

  describe "method decisions" $ do
    it "allows the safe datetime method and emits nothing" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let serde = Serde defaultSerdeConfig emitSerdeEvent
      serdeMethodAllowed "datetime" "datetime" "fromisoformat"
        `shouldBe` True
      allowed <- refuseSerdeMethod serde "datetime" "datetime" "fromisoformat"
      allowed `shouldBe` True
      readIORef events `shouldReturn` []
      unregister

    it "emits a method-blocked event for a refused method" $ do
      events <- newIORef []
      unregister <-
        registerSerdeEventListener $ \event ->
          modifyIORef' events (<> [event])
      let serde = Serde defaultSerdeConfig emitSerdeEvent
      serdeMethodAllowed "tests" "Other" "dangerous" `shouldBe` False
      refused <- refuseSerdeMethod serde "tests" "Other" "dangerous"
      refused `shouldBe` False
      readIORef events
        `shouldReturn` [methodBlockedEvent "tests" "Other" "dangerous"]
      readIORef events
        `shouldReturn` [SerdeEvent MethodBlocked "tests" "Other" (Just "dangerous")]
      unregister
