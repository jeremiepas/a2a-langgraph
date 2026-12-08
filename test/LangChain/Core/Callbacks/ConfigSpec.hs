module LangChain.Core.Callbacks.ConfigSpec (spec) where

import Data.Aeson (Value (String), object, toJSON, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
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
  , configRecursionLimit
  , defaultRunnableConfig
  , dispatchCustomEvent
  , dispatchCustomEventWith
  , ensureConfig
  )
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldThrow
  )

-- | The tests of the run configuration: the defaults, the ensured values, the
-- extra keys folded into the configurable map and the model and checkpoint
-- namespace copied into the metadata, plus the custom-event dispatch of a
-- configuration.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.Config" $ do
  describe "ensureConfig" $ do
    it "returns the default configuration with recursion limit 25" $ do
      let ensured = ensureConfig defaultRunnableConfig Nothing
      rcTags ensured `shouldBe` []
      rcMetadata ensured `shouldBe` Map.empty
      isNoCallbacks (rcCallbacks ensured) `shouldBe` True
      rcRunName ensured `shouldBe` Nothing
      rcMaxConcurrency ensured `shouldBe` Nothing
      configRecursionLimit ensured `shouldBe` 25
      rcConfigurable ensured `shouldBe` Map.empty
      rcRunId ensured `shouldBe` Nothing
      rcExtra ensured `shouldBe` Map.empty

    it "ensures every value and leaves the input untouched" $ do
      eventsRef <- newIORef []
      let handler = recordingHandler eventsRef
          runId = RunId "00000000-0000-0000-0000-000000000007"
          input =
            defaultRunnableConfig
              { rcTags = ["tag1", "tag2"]
              , rcMetadata = Map.fromList [("foo", String "bar")]
              , rcCallbacks = HandlerList [handler]
              , rcRunName = Just "test"
              , rcMaxConcurrency = Just 1
              , rcRecursionLimit = Just 100
              , rcConfigurable = Map.fromList [("baz", String "qux")]
              , rcRunId = Just runId
              , rcExtra = Map.fromList [("something", String "else")]
              }
          ensured = ensureConfig defaultRunnableConfig (Just input)
      rcTags ensured `shouldBe` ["tag1", "tag2"]
      rcMetadata ensured `shouldBe` Map.fromList [("foo", String "bar")]
      handlerNames (rcCallbacks ensured) `shouldBe` ["recorder"]
      rcRunName ensured `shouldBe` Just "test"
      rcMaxConcurrency ensured `shouldBe` Just 1
      rcRecursionLimit ensured `shouldBe` Just 100
      configRecursionLimit ensured `shouldBe` 100
      rcConfigurable ensured
        `shouldBe` Map.fromList
          [ ("baz", String "qux")
          , ("something", String "else")
          ]
      rcRunId ensured `shouldBe` Just runId
      rcExtra ensured `shouldBe` Map.empty
      rcTags input `shouldBe` ["tag1", "tag2"]
      rcMetadata input `shouldBe` Map.fromList [("foo", String "bar")]
      handlerNames (rcCallbacks input) `shouldBe` ["recorder"]
      rcConfigurable input `shouldBe` Map.fromList [("baz", String "qux")]
      rcExtra input `shouldBe` Map.fromList [("something", String "else")]

    it "copies model and checkpoint_ns from configurable into metadata" $ do
      let input =
            defaultRunnableConfig
              { rcConfigurable =
                  Map.fromList
                    [ ("model", String "gpt-5.5")
                    , ("checkpoint_ns", String "ns-1")
                    ]
              , rcMetadata = Map.fromList [("nooverride", toJSON (18 :: Int))]
              }
          ensured = ensureConfig defaultRunnableConfig (Just input)
      rcMetadata ensured
        `shouldBe` Map.fromList
          [ ("nooverride", toJSON (18 :: Int))
          , ("model", String "gpt-5.5")
          , ("checkpoint_ns", String "ns-1")
          ]
      rcConfigurable ensured
        `shouldBe` Map.fromList
          [ ("model", String "gpt-5.5")
          , ("checkpoint_ns", String "ns-1")
          ]

    it "copies a top-level model through configurable into metadata" $ do
      let input =
            defaultRunnableConfig
              { rcExtra = Map.fromList [("model", String "gpt-5.5")]
              , rcMetadata = Map.fromList [("nooverride", toJSON (18 :: Int))]
              }
          ensured = ensureConfig defaultRunnableConfig (Just input)
      rcMetadata ensured
        `shouldBe` Map.fromList
          [ ("nooverride", toJSON (18 :: Int))
          , ("model", String "gpt-5.5")
          ]
      rcConfigurable ensured `shouldBe` Map.fromList [("model", String "gpt-5.5")]

    it "keeps metadata model over configurable model" $ do
      let input =
            defaultRunnableConfig
              { rcConfigurable =
                  Map.fromList [("model", String "from-configurable")]
              , rcMetadata = Map.fromList [("model", String "from-metadata")]
              }
          ensured = ensureConfig defaultRunnableConfig (Just input)
      Map.lookup "model" (rcMetadata ensured)
        `shouldBe` Just (String "from-metadata")
      Map.lookup "model" (rcConfigurable ensured)
        `shouldBe` Just (String "from-configurable")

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

-- | Whether a callback specification has no handler at all.
isNoCallbacks :: CallbackSpec -> Bool
isNoCallbacks NoCallbacks = True
isNoCallbacks _ = False

-- | The names of the handlers in a plain handler list.
handlerNames :: CallbackSpec -> [Text]
handlerNames (HandlerList handlers) = map handlerName handlers
handlerNames _ = []

-- | A handler that appends every event it receives to a reference.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler eventsRef =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = \event -> modifyIORef' eventsRef (event :)
    }
