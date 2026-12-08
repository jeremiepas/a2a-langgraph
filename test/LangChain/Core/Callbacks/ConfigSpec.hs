module LangChain.Core.Callbacks.ConfigSpec (spec) where

import Data.Aeson (Value (String), object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , defaultRunnableConfig
  , dispatchCustomEvent
  , dispatchCustomEventWith
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldThrow
  )

-- | The tests of the configuration dispatch of a custom event: the active run
-- of the configuration, the missing parent run and the refused extra argument.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Config" $ do
  describe "dispatchCustomEvent" $ do
    it "dispatches event1 and event2 with run identifier 00000000-0000-0000-0000-000000000007, no tags and no metadata" $ do
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          config =
            defaultRunnableConfig
              { rcCallbacks = HandlerList [recordingHandler eventsRef]
              , rcRunId = Just runId
              }
          payload = object ["x" .= (1 :: Int)]
      dispatchCustomEvent config "event1" payload
      dispatchCustomEvent config "event2" payload
      recorded <- reverse <$> readIORef eventsRef
      let customs = [(meta, name, data') | EvCustom meta name data' <- recorded]
      length customs `shouldBe` 2
      map (\(meta, _, _) -> eventRunId meta) customs
        `shouldBe` [runId, runId]
      map (\(meta, _, _) -> eventTags meta) customs
        `shouldBe` [[], []]
      map (\(meta, _, _) -> eventMetadata meta) customs
        `shouldBe` [Map.empty, Map.empty]
      map (\(_, name, _) -> name) customs
        `shouldBe` ["event1", "event2"]
      map (\(_, _, data') -> data') customs
        `shouldBe` [payload, payload]

    it "fails with NoParentRun outside a run and dispatches nothing" $ do
      eventsRef <- newIORef []
      let config =
            defaultRunnableConfig
              { rcCallbacks = HandlerList [recordingHandler eventsRef]
              }
      dispatchCustomEvent config "event1" (object ["x" .= (1 :: Int)])
        `shouldThrow` (== NoParentRun)
      recorded <- readIORef eventsRef
      length recorded `shouldBe` 0

    it "refuses an extra dispatch argument with ExtraDispatchArgument" $ do
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          config =
            defaultRunnableConfig
              { rcCallbacks = HandlerList [recordingHandler eventsRef]
              , rcRunId = Just runId
              }
      dispatchCustomEventWith
        config
        "event1"
        (object ["x" .= (1 :: Int)])
        (Map.fromList [("extra", String "value")])
        `shouldThrow` (== ExtraDispatchArgument)
      recorded <- readIORef eventsRef
      length recorded `shouldBe` 0

-- | A handler that appends every event it receives to a reference.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler eventsRef =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event -> modifyIORef' eventsRef (event :)
    }
