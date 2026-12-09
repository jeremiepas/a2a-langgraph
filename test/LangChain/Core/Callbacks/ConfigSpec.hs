module LangChain.Core.Callbacks.ConfigSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * The default configuration
-- * Ensuring keeps the input untouched
-- * Two configurable keys are copied into the metadata
-- * The metadata wins over the configurable value
-- * A manager and a handler list merge without touching the inputs
-- * Tags and metadata merge
-- * The default recursion limit does not win
-- * Replacing the callbacks drops the run name and identifier
-- * A partial patch keeps the other values
-- * A function receives its run's configuration
-- * A plain function receives only its input

import Data.Aeson (Value (String), object, toJSON, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , CallbackManager (..)
  , CallbackSpec (..)
  , EventMeta (..)
  , RunId (..)
  , emptyManager
  , noopHandler
  )
import LangChain.Core.Callbacks.Config
  ( ConfigPatch (..)
  , RunnableConfig (..)
  , callWithConfig
  , configCallbackManager
  , configRecursionLimit
  , configRunId
  , configurableValue
  , configsForBatch
  , defaultRunnableConfig
  , dispatchCustomEvent
  , dispatchCustomEventWith
  , ensureConfig
  , mergeConfigs
  , patchConfig
  )
import LangChain.Core.Callbacks.TestSupport (recordingHandler)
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

  describe "mergeConfigs" $ do
    it "merges a manager with a handler list without mutating either input" $ do
      let stdoutHandler = noopHandler "stdout"
          consoleHandler = noopHandler "console"
          managerConfig =
            defaultRunnableConfig
              { rcCallbacks =
                  ManagerCallbacks
                    emptyManager {managerHandlers = [stdoutHandler]}
              }
          listConfig =
            defaultRunnableConfig {rcCallbacks = HandlerList [consoleHandler]}
          managerFirst = mergeConfigs [managerConfig, listConfig]
          listFirst = mergeConfigs [listConfig, managerConfig]
      managerHandlerNames (rcCallbacks managerFirst)
        `shouldBe` ["stdout", "console"]
      managerHandlerNames (rcCallbacks listFirst)
        `shouldBe` ["stdout", "console"]
      managerHandlerNames (rcCallbacks managerConfig) `shouldBe` ["stdout"]
      handlerNames (rcCallbacks listConfig) `shouldBe` ["console"]

    it "concatenates two handler lists" $ do
      let consoleHandler = noopHandler "console"
          streamingHandler = noopHandler "streaming"
          merged =
            mergeConfigs
              [ defaultRunnableConfig {rcCallbacks = HandlerList [consoleHandler]}
              , defaultRunnableConfig {rcCallbacks = HandlerList [streamingHandler]}
              ]
      handlerNames (rcCallbacks merged) `shouldBe` ["console", "streaming"]

    it "merges two callback managers" $ do
      let stdoutHandler = noopHandler "stdout"
          consoleHandler = noopHandler "console"
          merged =
            mergeConfigs
              [ defaultRunnableConfig
                  { rcCallbacks =
                      ManagerCallbacks
                        emptyManager {managerHandlers = [stdoutHandler]}
                  }
              , defaultRunnableConfig
                  { rcCallbacks =
                      ManagerCallbacks
                        emptyManager {managerHandlers = [consoleHandler]}
                  }
              ]
      managerHandlerNames (rcCallbacks merged) `shouldBe` ["stdout", "console"]

    it "keeps only the handler list when merging with a handlerless group manager" $ do
      let consoleHandler = noopHandler "console"
          stdoutHandler = noopHandler "stdout"
          emptyGroup =
            defaultRunnableConfig {rcCallbacks = ManagerCallbacks emptyManager}
          listConfig =
            defaultRunnableConfig {rcCallbacks = HandlerList [consoleHandler]}
          managerConfig =
            defaultRunnableConfig
              { rcCallbacks =
                  ManagerCallbacks
                    emptyManager {managerHandlers = [stdoutHandler]}
              }
      managerHandlerNames (rcCallbacks (mergeConfigs [emptyGroup, listConfig]))
        `shouldBe` ["console"]
      managerHandlerNames (rcCallbacks (mergeConfigs [listConfig, emptyGroup]))
        `shouldBe` ["console"]
      managerHandlerNames (rcCallbacks (mergeConfigs [emptyGroup, managerConfig]))
        `shouldBe` ["stdout"]

    it "sorts and deduplicates tags and merges lc_versions one level deeper" $ do
      let left =
            defaultRunnableConfig
              { rcTags = ["b", "a"]
              , rcMetadata =
                  Map.fromList
                    [ ("user_id", String "U1")
                    , ("lc_versions", object ["core" .= ("1" :: String)])
                    ]
              }
          right =
            defaultRunnableConfig
              { rcTags = ["a", "c"]
              , rcMetadata =
                  Map.fromList
                    [ ("correlation_id", String "C1")
                    , ("lc_versions", object ["openai" .= ("2" :: String)])
                    ]
              }
          merged = mergeConfigs [left, right]
      rcTags merged `shouldBe` ["a", "b", "c"]
      rcMetadata merged
        `shouldBe` Map.fromList
          [ ("user_id", String "U1")
          , ("correlation_id", String "C1")
          , ( "lc_versions"
            , object
                [ "core" .= ("1" :: String)
                , "openai" .= ("2" :: String)
                ]
            )
          ]
      rcTags left `shouldBe` ["b", "a"]
      Map.lookup "lc_versions" (rcMetadata left)
        `shouldBe` Just (object ["core" .= ("1" :: String)])

    it "merges configurable values with the later value winning" $ do
      let left =
            defaultRunnableConfig
              { rcConfigurable =
                  Map.fromList
                    [ ("thread_id", String "T1")
                    , ("user_id", String "old")
                    ]
              }
          right =
            defaultRunnableConfig
              { rcConfigurable = Map.fromList [("user_id", String "U1")]
              }
          merged = mergeConfigs [left, right]
      rcConfigurable merged
        `shouldBe` Map.fromList
          [ ("thread_id", String "T1")
          , ("user_id", String "U1")
          ]
      rcConfigurable left
        `shouldBe` Map.fromList
          [ ("thread_id", String "T1")
          , ("user_id", String "old")
          ]

    it "keeps recursion limit 50 when the other configuration carries the default 25" $ do
      let limited = defaultRunnableConfig {rcRecursionLimit = Just 50}
          defaulted = defaultRunnableConfig {rcRecursionLimit = Just 25}
          unset = defaultRunnableConfig
      configRecursionLimit (mergeConfigs [limited, defaulted]) `shouldBe` 50
      configRecursionLimit (mergeConfigs [limited, unset]) `shouldBe` 50
      configRecursionLimit (mergeConfigs [defaulted, limited]) `shouldBe` 50
      configRecursionLimit (mergeConfigs [defaulted]) `shouldBe` 25

    it "lets any other recursion limit replace the earlier one" $ do
      let limited = defaultRunnableConfig {rcRecursionLimit = Just 50}
          higher = defaultRunnableConfig {rcRecursionLimit = Just 100}
      configRecursionLimit (mergeConfigs [limited, higher]) `shouldBe` 100
      rcRecursionLimit (mergeConfigs [limited, higher]) `shouldBe` Just 100

  describe "mergeConfigs metadata" $ do
    it "preserves both nested lc_versions maps" $ do
      mergeMetadataConfigs
        ( Map.fromList
            [ ( "lc_versions"
              , object ["langchain-core" .= ("0.3.1" :: String)]
              )
            , ("user_id", String "abc")
            ]
        )
        ( Map.fromList
            [ ( "lc_versions"
              , object ["langchain-anthropic" .= ("1.3.3" :: String)]
              )
            , ("run", String "x")
            ]
        )
        `shouldBe` Map.fromList
          [ ( "lc_versions"
            , object
                [ "langchain-core" .= ("0.3.1" :: String)
                , "langchain-anthropic" .= ("1.3.3" :: String)
                ]
            )
          , ("user_id", String "abc")
          , ("run", String "x")
          ]

    it "lets the last writer win within lc_versions" $ do
      mergeMetadataConfigs
        (Map.fromList [("lc_versions", object ["pkg" .= ("1.0" :: String)])])
        (Map.fromList [("lc_versions", object ["pkg" .= ("2.0" :: String)])])
        `shouldBe` Map.fromList
          [("lc_versions", object ["pkg" .= ("2.0" :: String)])]

    it "replaces generic nested metadata as a whole" $ do
      mergeMetadataConfigs
        ( Map.fromList
            [ ("versions", object ["app" .= ("1.0" :: String)])
            , ("nested", object ["a" .= ("1" :: String)])
            ]
        )
        ( Map.fromList
            [ ("versions", object ["plugin" .= ("2.0" :: String)])
            , ("nested", object ["b" .= ("2" :: String)])
            ]
        )
        `shouldBe` Map.fromList
          [ ("versions", object ["plugin" .= ("2.0" :: String)])
          , ("nested", object ["b" .= ("2" :: String)])
          ]

    it "lets a non-map overwrite an lc_versions map" $ do
      mergeMetadataConfigs
        (Map.fromList [("lc_versions", object ["nested" .= ("value" :: String)])])
        (Map.fromList [("lc_versions", String "flat")])
        `shouldBe` Map.fromList [("lc_versions", String "flat")]

    it "lets an lc_versions map overwrite a non-map" $ do
      mergeMetadataConfigs
        (Map.fromList [("lc_versions", String "flat")])
        (Map.fromList [("lc_versions", object ["nested" .= ("value" :: String)])])
        `shouldBe` Map.fromList
          [("lc_versions", object ["nested" .= ("value" :: String)])]

    it "copies a non-overlapping lc_versions map" $ do
      mergeMetadataConfigs
        ( Map.fromList
            [ ("lc_versions", object ["a" .= ("1" :: String)])
            , ("extras", object ["x" .= ("y" :: String)])
            ]
        )
        Map.empty
        `shouldBe` Map.fromList
          [ ("lc_versions", object ["a" .= ("1" :: String)])
          , ("extras", object ["x" .= ("y" :: String)])
          ]

    it "merges two empty metadata maps to the empty map" $ do
      mergeMetadataConfigs Map.empty Map.empty `shouldBe` Map.empty

    it "keeps the incoming lc_versions when the base is empty" $ do
      let incoming =
            Map.fromList [("lc_versions", object ["pkg" .= ("1.0" :: String)])]
      mergeMetadataConfigs Map.empty incoming `shouldBe` incoming

    it "keeps the base lc_versions when the incoming is empty" $ do
      let base =
            Map.fromList [("lc_versions", object ["pkg" .= ("1.0" :: String)])]
      mergeMetadataConfigs base Map.empty `shouldBe` base

    it "accumulates lc_versions over three configurations" $ do
      let config metadata =
            defaultRunnableConfig {rcMetadata = metadata}
          merged =
            mergeConfigs
              [ config (Map.fromList [("lc_versions", object ["a" .= ("1" :: String)])])
              , config (Map.fromList [("lc_versions", object ["b" .= ("2" :: String)])])
              , config (Map.fromList [("lc_versions", object ["c" .= ("3" :: String)])])
              ]
      rcMetadata merged
        `shouldBe` Map.fromList
          [ ( "lc_versions"
            , object
                [ "a" .= ("1" :: String)
                , "b" .= ("2" :: String)
                , "c" .= ("3" :: String)
                ]
            )
          ]

  describe "patchConfig" $ do
    it "drops the run name and run identifier when the callbacks are replaced" $ do
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          oldManager = emptyManager {managerHandlers = [noopHandler "old"]}
          newManager = emptyManager {managerHandlers = [noopHandler "new"]}
          config =
            defaultRunnableConfig
              { rcCallbacks = ManagerCallbacks oldManager
              , rcRunName = Just "test"
              , rcRunId = Just runId
              }
          patched =
            patchConfig emptyPatch {patchCallbacks = Just newManager} config
      managerHandlerNames (rcCallbacks patched) `shouldBe` ["new"]
      rcRunName patched `shouldBe` Nothing
      rcRunId patched `shouldBe` Nothing
      managerHandlerNames (rcCallbacks config) `shouldBe` ["old"]
      rcRunName config `shouldBe` Just "test"
      rcRunId config `shouldBe` Just runId

    it "keeps maximum concurrency and merges configurable values in a partial patch" $ do
      let config =
            defaultRunnableConfig
              { rcRecursionLimit = Just 100
              , rcMaxConcurrency = Just 4
              , rcConfigurable = Map.fromList [("thread_id", String "T1")]
              }
          patched =
            patchConfig
              emptyPatch
                { patchRecursionLimit = Just 5
                , patchConfigurable =
                    Map.fromList [("user_id", String "U1")]
                }
              config
      configRecursionLimit patched `shouldBe` 5
      rcMaxConcurrency patched `shouldBe` Just 4
      rcConfigurable patched
        `shouldBe` Map.fromList
          [ ("thread_id", String "T1")
          , ("user_id", String "U1")
          ]
      rcRecursionLimit config `shouldBe` Just 100
      rcMaxConcurrency config `shouldBe` Just 4

  describe "configsForBatch" $ do
    it "gives the run identifier to the first of three configurations only" $ do
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          config = defaultRunnableConfig {rcRunId = Just runId}
          configs = configsForBatch config 3
      length configs `shouldBe` 3
      map rcRunId configs `shouldBe` [Just runId, Nothing, Nothing]
      map rcRunId (configsForBatch defaultRunnableConfig 3)
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "accessors" $ do
    it "reads the run identifier, the configurable value and the manager of a configuration" $ do
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          config =
            defaultRunnableConfig
              { rcRunId = Just runId
              , rcTags = ["alpha"]
              , rcMetadata = Map.fromList [("user_id", String "U1")]
              , rcConfigurable = Map.fromList [("thread_id", String "T1")]
              }
          manager = configCallbackManager config
      configRunId config `shouldBe` runId
      configurableValue "thread_id" config `shouldBe` Just (String "T1")
      configurableValue "missing" config `shouldBe` Nothing
      managerParentRunId manager `shouldBe` Just runId
      managerTags manager `shouldBe` ["alpha"]
      managerMetadata manager `shouldBe` Map.fromList [("user_id", String "U1")]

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

  describe "callWithConfig" $ do
    it "gives the function a configuration whose callback manager has the run id as parent" $ do
      calleeRef <- newIORef Nothing
      eventsRef <- newIORef []
      let runId = RunId "00000000-0000-0000-0000-000000000007"
          config =
            defaultRunnableConfig
              { rcTags = ["alpha"]
              , rcMetadata = Map.fromList [("user_id", String "U1")]
              , rcCallbacks = HandlerList [recordingHandler eventsRef]
              , rcRunName = Just "parent"
              , rcConfigurable = Map.fromList [("thread_id", String "T1")]
              , rcRunId = Just runId
              }
      callWithConfig config $ \callee ->
        modifyIORef' calleeRef (const (Just callee))
      recordedCallee <- readIORef calleeRef
      let callee = fromMaybe (error "callWithConfig did not call the function") recordedCallee
          manager = configCallbackManager callee
      managerParentRunId manager `shouldBe` Just runId
      rcTags callee `shouldBe` ["alpha"]
      rcMetadata callee `shouldBe` Map.fromList [("user_id", String "U1")]
      rcConfigurable callee `shouldBe` Map.fromList [("thread_id", String "T1")]
      rcRunName callee `shouldBe` Nothing
      rcRunId callee `shouldBe` Nothing
      dispatchCustomEvent callee "event1" (object ["x" .= (1 :: Int)])
      recorded <- reverse <$> readIORef eventsRef
      [eventRunId meta | EvCustom meta _ _ <- recorded] `shouldBe` [runId]

    it "calls a plain function with its input only and reads no configuration" $ do
      eventsRef <- newIORef []
      let config =
            defaultRunnableConfig
              { rcCallbacks = HandlerList [recordingHandler eventsRef]
              , rcRunName = Just "parent"
              , rcRunId = Just (RunId "00000000-0000-0000-0000-000000000007")
              }
      result <- callWithConfig config $ \_ -> pure ("only the input" :: Text)
      result `shouldBe` "only the input"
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

-- | The names of the handlers of the manager inside a callback specification.
managerHandlerNames :: CallbackSpec -> [Text]
managerHandlerNames (ManagerCallbacks manager) =
  map handlerName (managerHandlers manager)
managerHandlerNames _ = []

-- | Merge two metadata maps through two configurations and keep the metadata.
mergeMetadataConfigs ::
  Map.Map Text Value ->
  Map.Map Text Value ->
  Map.Map Text Value
mergeMetadataConfigs leftMetadata rightMetadata =
  rcMetadata
    ( mergeConfigs
        [ defaultRunnableConfig {rcMetadata = leftMetadata}
        , defaultRunnableConfig {rcMetadata = rightMetadata}
        ]
    )

-- | A patch that keeps every value of the configuration.
emptyPatch :: ConfigPatch
emptyPatch =
  ConfigPatch
    { patchCallbacks = Nothing
    , patchRecursionLimit = Nothing
    , patchMaxConcurrency = Nothing
    , patchRunName = Nothing
    , patchConfigurable = Map.empty
    }
