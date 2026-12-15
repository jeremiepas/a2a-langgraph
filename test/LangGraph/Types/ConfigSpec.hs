module LangGraph.Types.ConfigSpec (spec) where

import Control.Exception (throwIO)
import Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import Data.IORef (newIORef, readIORef, modifyIORef)
import Data.Maybe (isNothing)
import qualified Data.Map as Map
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (configCheckpoint, configNamespace, configThreadId)
  , CheckpointNamespace (..)
  , MetadataValue (MetaMap, MetaText)
  , ThreadId (..)
  )
import LangGraph.Store.Base
  ( IndexSpec (IndexDefault)
  , Item (itemValue)
  , Namespace (..)
  , storeGet
  , storePut
  )
import LangGraph.Store.Memory (MemoryStore (..), newMemoryStore)
import LangGraph.Types
  ( ConfigValue (ConfigText)
  , Durability (DurabilityAsync)
  , GraphError (GraphRecursionError)
  , RecursionLimit (RecursionLimitDefault, RecursionLimitExplicit)
  , RunConfig (..)
  , Value
  )
import LangGraph.Types.Config
  ( ConfigPatch (..)
  , configWithoutRuntime
  , defaultRecursionLimit
  , defaultRunConfig
  , ensureConfig
  , getStore
  , getStreamWriter
  , mergeConfigs
  , patchConfig
  , patchConfigurable
  , recursionLimitValue
  , resolveDefaultRecursionLimit
  , toCheckpointConfig
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldThrow
  )

-- | The tests of the run configuration.
spec :: Spec
spec = describe "LangGraph.Types.Config" $ do
  it "gives a default configuration with empty tags, metadata and configurable, async durability, the default recursion limit, no store and a writer that ignores its argument" $ do
    let config = defaultRunConfig
    configTags config `shouldBe` []
    configMetadata config `shouldBe` Map.empty
    configConfigurable config `shouldBe` Map.empty
    configRecursionLimit config `shouldBe` RecursionLimitDefault
    configRunName config `shouldBe` Nothing
    configRunId config `shouldBe` Nothing
    configMaxConcurrency config `shouldBe` Nothing
    configDurability config `shouldBe` Just DurabilityAsync
    isNothing (configStore config) `shouldBe` True
    configStreamWriter config undefined `shouldReturn` ()
  it "merges two configurations, concatenating the tags and letting the later value win per metadata and configurable key" $ do
    let a = defaultRunConfig
            { configTags = ["alpha"]
            , configMetadata = Map.singleton "user_id" (MetaText "U1")
            , configConfigurable =
                Map.fromList [ ("shared", ConfigText "from_a")
                             , ("only_a", ConfigText "A") ]
            }
        b = defaultRunConfig
            { configTags = ["beta"]
            , configMetadata = Map.singleton "correlation_id" (MetaText "C1")
            , configConfigurable =
                Map.fromList [ ("shared", ConfigText "from_b")
                             , ("only_b", ConfigText "B") ]
            }
    let merged = mergeConfigs [a, b]
    configMetadata merged
      `shouldBe` Map.fromList
        [ ("user_id", MetaText "U1")
        , ("correlation_id", MetaText "C1") ]
    configTags merged `shouldBe` ["alpha", "beta"]
    configConfigurable merged
      `shouldBe` Map.fromList
        [ ("shared", ConfigText "from_b")
        , ("only_a", ConfigText "A")
        , ("only_b", ConfigText "B") ]
  it "merges lc_versions one level deeper than other metadata maps" $ do
    let a = defaultRunConfig
            { configMetadata =
                Map.fromList
                  [ ("lc_versions",
                      MetaMap
                        (Map.fromList
                           [ ("langgraph", MetaText "1.0")
                           , ("langchain-core", MetaText "2.0") ]))
                  , ("other", MetaMap (Map.fromList [ ("key", MetaText "a") ])) ]
            }
        b = defaultRunConfig
            { configMetadata =
                Map.fromList
                  [ ("lc_versions",
                      MetaMap
                        (Map.fromList
                           [ ("langgraph", MetaText "1.1")
                           , ("langchain-community", MetaText "0.5") ]))
                  , ("other", MetaMap (Map.fromList [ ("key", MetaText "b") ])) ]
            }
    let merged = mergeConfigs [a, b]
    configMetadata merged `shouldBe`
      Map.fromList
        [ ("lc_versions",
            MetaMap
              (Map.fromList
                 [ ("langgraph", MetaText "1.1")
                 , ("langchain-core", MetaText "2.0")
                 , ("langchain-community", MetaText "0.5") ]))
        , ("other", MetaMap (Map.fromList [ ("key", MetaText "b") ])) ]
  it "skips absent values, empty lists and empty maps while keeping an empty text" $ do
    let a = defaultRunConfig
            { configTags = ["alpha"]
            , configMetadata = Map.singleton "user_id" (MetaText "")
            , configRunName = Just "name"
            }
        b = defaultRunConfig
            { configTags = []
            , configMetadata = Map.empty
            , configRunId = Just "id"
            }
    let merged = mergeConfigs [a, b]
    configTags merged `shouldBe` ["alpha"]
    configMetadata merged `shouldBe` Map.singleton "user_id" (MetaText "")
    configRunName merged `shouldBe` Just "name"
    configRunId merged `shouldBe` Just "id"
  it "sees the bound and invoke-time configurable values in a node" $ do
    let parent = defaultRunConfig
            { configConfigurable = Map.singleton "ls_agent_type" (ConfigText "root") }
        child = defaultRunConfig
            { configConfigurable = Map.singleton "thread_id" (ConfigText "T1") }
    let merged = ensureConfig (Just parent) [child]
    configConfigurable merged `shouldBe`
      Map.fromList
        [ ("ls_agent_type", ConfigText "root")
        , ("thread_id", ConfigText "T1") ]
  it "drops the inherited checkpoint namespace and id when the child names a thread id" $ do
    let parent = defaultRunConfig
            { configConfigurable =
                Map.fromList
                  [ ("checkpoint_ns", ConfigText "p:parent-task")
                  , ("checkpoint_id", ConfigText "cid") ] }
        child = defaultRunConfig
            { configConfigurable = Map.singleton "thread_id" (ConfigText "child") }
    let merged = ensureConfig (Just parent) [child]
    configConfigurable merged `shouldBe` Map.singleton "thread_id" (ConfigText "child")
  it "keeps the parent thread id and checkpoint namespace when the child names no coordinate" $ do
    let parent = defaultRunConfig
            { configConfigurable =
                Map.fromList
                  [ ("thread_id", ConfigText "parent")
                  , ("checkpoint_ns", ConfigText "p:parent-task") ] }
        child = defaultRunConfig
            { configConfigurable = Map.singleton "ls_agent_type" (ConfigText "subagent") }
    let merged = ensureConfig (Just parent) [child]
    configConfigurable merged `shouldBe`
      Map.fromList
        [ ("thread_id", ConfigText "parent")
        , ("checkpoint_ns", ConfigText "p:parent-task")
        , ("ls_agent_type", ConfigText "subagent") ]
  it "patches one scalar field and one configurable key and leaves every other field untouched" $ do
    -- A stream writer that records every value it receives.
    written <- newIORef ([] :: [Value])
    let
      writer :: Value -> IO ()
      writer v = modifyIORef written ((:) v)
      base = defaultRunConfig
        { configTags = ["alpha"]
        , configMetadata = Map.singleton "user_id" (MetaText "U1")
        , configRecursionLimit = RecursionLimitExplicit 50
        , configConfigurable =
            Map.fromList [ ("ls_agent_type", ConfigText "root")
                         , ("thread_id", ConfigText "T1") ]
        , configRunName = Just "name"
        , configRunId = Just "id"
        , configMaxConcurrency = Just 4
        , configDurability = Just DurabilityAsync
        , configStreamWriter = writer
        }
    -- Patch one scalar field (the run id) and one configurable key.
    let patched =
          patchConfigurable (Map.singleton "ls_agent_type" (ConfigText "child"))
            $ patchConfig
                (ConfigPatch
                  { configPatchRunName = Nothing
                  , configPatchRunId = Just "new-id"
                  , configPatchMaxConcurrency = Nothing })
                base
    -- The patched fields.
    configRunId patched `shouldBe` Just "new-id"
    Map.lookup "ls_agent_type" (configConfigurable patched)
      `shouldBe` Just (ConfigText "child")
    -- Every other field is untouched.
    configRunName patched `shouldBe` Just "name"
    configMaxConcurrency patched `shouldBe` Just 4
    configTags patched `shouldBe` ["alpha"]
    configMetadata patched `shouldBe` Map.singleton "user_id" (MetaText "U1")
    configRecursionLimit patched `shouldBe` RecursionLimitExplicit 50
    configDurability patched `shouldBe` Just DurabilityAsync
    configConfigurable patched
      `shouldBe` Map.fromList [ ("ls_agent_type", ConfigText "child")
                             , ("thread_id", ConfigText "T1") ]
    isNothing (configStore patched) `shouldBe` True
    -- The stream writer is untouched: it still records its argument.
    configStreamWriter patched (Aeson.String "hello") `shouldReturn` ()
    readIORef written `shouldReturn` [Aeson.String "hello"]
  it "resolves the default to 10007 and reads LANGGRAPH_DEFAULT_RECURSION_LIMIT once at process start" $ do
    -- The environment variable is read once; the test process does not set it.
    defaultRecursionLimit `shouldBe` 10007
    recursionLimitValue defaultRunConfig `shouldBe` 10007
    recursionLimitValue
      defaultRunConfig { configRecursionLimit = RecursionLimitExplicit 50 }
      `shouldBe` 50
    -- The environment override: an integer replaces the default, anything else
    -- falls back to 10007.
    resolveDefaultRecursionLimit "25" `shouldBe` 25
    resolveDefaultRecursionLimit "" `shouldBe` 10007
    resolveDefaultRecursionLimit "many" `shouldBe` 10007
  it "keeps an earlier explicit recursion limit of 50 when the later limit is the injected default" $ do
    let a = defaultRunConfig { configRecursionLimit = RecursionLimitExplicit 50 }
        b = defaultRunConfig { configRecursionLimit = RecursionLimitDefault }
    configRecursionLimit (mergeConfigs [a, b]) `shouldBe` RecursionLimitExplicit 50
  it "replaces an earlier limit when the later limit explicitly sets 10007" $ do
    let a = defaultRunConfig { configRecursionLimit = RecursionLimitExplicit 50 }
        b = defaultRunConfig { configRecursionLimit = RecursionLimitExplicit 10007 }
    configRecursionLimit (mergeConfigs [a, b]) `shouldBe` RecursionLimitExplicit 10007
  it "fails a run with a graph recursion error when the limit is one" $ do
    -- A two-node run counts one step per node and fails once the steps
    -- reach the effective recursion limit.
    let config = defaultRunConfig { configRecursionLimit = RecursionLimitExplicit 1 }
        limit = recursionLimitValue config
        runSteps :: Int -> IO ()
        runSteps n
          | n >= limit = throwIO (GraphRecursionError limit)
          | n >= 2 = pure ()
          | otherwise = runSteps (n + 1)
    runSteps 0 `shouldThrow` (== GraphRecursionError 1)
  it "reads the store through getStore and writes a custom part through getStreamWriter" $ do
    memory <- newMemoryStore Nothing
    let store = memoryStore memory
        namespace = Namespace ["values"]
        value = object ["bar" .= (2 :: Int)]
    _ <- storePut store namespace "foo" value IndexDefault Nothing
    written <- newIORef ([] :: [Value])
    let
      writer :: Value -> IO ()
      writer v = modifyIORef written ((:) v)
      config = defaultRunConfig
        { configStore = Just store
        , configStreamWriter = writer
        }
    case getStore config of
      Just configStore -> do
        result <- storeGet configStore namespace "foo" Nothing
        case result of
          Right (Just item) -> itemValue item `shouldBe` value
          Right Nothing -> expectationFailure "expected the stored item, got nothing"
          Left failure -> expectationFailure ("expected a successful result, got " <> show failure)
      Nothing -> expectationFailure "expected the configuration to carry a store"
    let custom = Aeson.String "Hello!"
    getStreamWriter config custom `shouldReturn` ()
    readIORef written `shouldReturn` [custom]
  it "returns Nothing from getStore when the configuration has no store and the no-op writer accepts and discards a value" $ do
    let config = defaultRunConfig
    isNothing (getStore config) `shouldBe` True
    getStreamWriter config undefined `shouldReturn` ()
  it "converts a configuration with a thread id and no checkpoint namespace to the empty namespace" $ do
    let config = defaultRunConfig { configConfigurable = Map.singleton "thread_id" (ConfigText "T1") }
    case toCheckpointConfig config of
      Just checkpointConfig -> do
        configThreadId checkpointConfig `shouldBe` ThreadId "T1"
        configNamespace checkpointConfig `shouldBe` Just (CheckpointNamespace "")
        configCheckpoint checkpointConfig `shouldBe` Nothing
      Nothing -> expectationFailure "expected a checkpoint configuration, got nothing"
  it "compares two configurations differing only in their store and writer as equal after configWithoutRuntime" $ do
    memory <- newMemoryStore Nothing
    let store = memoryStore memory
    written <- newIORef ([] :: [Value])
    let
      writer :: Value -> IO ()
      writer v = modifyIORef written ((:) v)
      a = defaultRunConfig
        { configStore = Just store
        , configStreamWriter = writer
        }
      b = defaultRunConfig
    configWithoutRuntime a `shouldBe` configWithoutRuntime b

