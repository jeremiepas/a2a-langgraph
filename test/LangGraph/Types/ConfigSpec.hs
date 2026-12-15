module LangGraph.Types.ConfigSpec (spec) where

import qualified Data.Aeson as Aeson
import Data.IORef (newIORef, readIORef, modifyIORef)
import Data.Maybe (isNothing)
import qualified Data.Map as Map
import LangGraph.Checkpoint.Base (MetadataValue (MetaMap, MetaText))
import LangGraph.Types
  ( ConfigValue (ConfigText)
  , Durability (DurabilityAsync)
  , RecursionLimit (RecursionLimitDefault, RecursionLimitExplicit)
  , RunConfig (..)
  , Value
  )
import LangGraph.Types.Config
  ( ConfigPatch (..)
  , defaultRunConfig
  , ensureConfig
  , mergeConfigs
  , patchConfig
  , patchConfigurable
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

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
