module LangGraph.Types.ConfigSpec (spec) where

import Data.Maybe (isNothing)
import qualified Data.Map as Map
import LangGraph.Types
  ( Durability (DurabilityAsync)
  , RecursionLimit (RecursionLimitDefault)
  , RunConfig (..)
  )
import LangGraph.Types.Config (defaultRunConfig)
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
