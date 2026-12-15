module LangGraph.Types.ConfigSpec (spec) where

import Data.Maybe (isNothing)
import qualified Data.Map as Map
import LangGraph.Checkpoint.Base (MetadataValue (MetaMap, MetaText))
import LangGraph.Types
  ( ConfigValue (ConfigText)
  , Durability (DurabilityAsync)
  , RecursionLimit (RecursionLimitDefault)
  , RunConfig (..)
  )
import LangGraph.Types.Config (defaultRunConfig, mergeConfigs)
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
