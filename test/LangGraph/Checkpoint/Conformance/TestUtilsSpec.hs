module LangGraph.Checkpoint.Conformance.TestUtilsSpec (spec) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSource (SourceInput, SourceLoop)
  , MetadataValue (MetaInt, MetaText)
  , ThreadId (..)
  , checkpointNamespace
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
  , generateMetadata
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The builders and their defaults.
spec :: Spec
spec = describe "test utils" $ do
  describe "generateCheckpoint" $ do
    it "builds a checkpoint with empty maps by default" $ do
      before <- getCurrentTime
      checkpoint <-
        generateCheckpoint Nothing Nothing Nothing Nothing
          :: IO (Checkpoint Text)
      after <- getCurrentTime
      checkpointVersion checkpoint `shouldBe` 1
      checkpointId checkpoint `shouldSatisfy` (/= CheckpointId "")
      checkpointTimestamp checkpoint `shouldSatisfy` (>= before)
      checkpointTimestamp checkpoint `shouldSatisfy` (<= after)
      checkpointValues checkpoint `shouldBe` Map.empty
      checkpointChannelVersions checkpoint `shouldBe` Map.empty
      checkpointVersionsSeen checkpoint `shouldBe` Map.empty
      checkpointUpdatedChannels checkpoint `shouldBe` Nothing

    it "keeps a supplied identifier, values, versions and versions seen" $ do
      let identifier = CheckpointId "cp1"
          values = Map.fromList [("msg", "hello" :: Text)]
          versions = Map.fromList [("msg", VersionInt 1)]
          versionsSeen =
            Map.fromList [("node", Map.fromList [("msg", VersionInt 1)])]
      checkpoint <-
        generateCheckpoint
          (Just identifier)
          (Just values)
          (Just versions)
          (Just versionsSeen)
          :: IO (Checkpoint Text)
      checkpointId checkpoint `shouldBe` identifier
      checkpointValues checkpoint `shouldBe` values
      checkpointChannelVersions checkpoint `shouldBe` versions
      checkpointVersionsSeen checkpoint `shouldBe` versionsSeen

  describe "generateConfig" $ do
    it "generates a config with an empty namespace by default" $ do
      config <- generateConfig Nothing Nothing Nothing
      configThreadId config `shouldSatisfy` (/= ThreadId "")
      checkpointNamespace config `shouldBe` CheckpointNamespace ""
      configCheckpoint config `shouldBe` Nothing
      configMetadata config `shouldBe` Map.empty
      configExtra config `shouldBe` Map.empty

    it "keeps a supplied thread, namespace and checkpoint identifier" $ do
      let thread = ThreadId "thread-1"
          namespace = CheckpointNamespace "child:1"
          identifier = CheckpointId "cp1"
      config <-
        generateConfig (Just thread) (Just namespace) (Just identifier)
      configThreadId config `shouldBe` thread
      configNamespace config `shouldBe` Just namespace
      configCheckpoint config `shouldBe` Just identifier

    it "generates a different thread for each call" $ do
      first <- generateConfig Nothing Nothing Nothing
      second <- generateConfig Nothing Nothing Nothing
      configThreadId first `shouldSatisfy` (/= configThreadId second)

  describe "generateMetadata" $ do
    it "generates metadata with source loop and step zero" $ do
      let metadata = generateMetadata Map.empty
      metadataSource metadata `shouldBe` Just SourceLoop
      metadataStep metadata `shouldBe` Just 0
      metadataParents metadata `shouldBe` Map.empty
      metadataRunId metadata `shouldBe` Nothing
      metadataExtra metadata `shouldBe` Map.empty

    it "keeps supplied extra keys" $ do
      let metadata =
            generateMetadata
              (Map.fromList [("custom", MetaText "value")])
      metadataExtra metadata
        `shouldBe` Map.fromList [("custom", MetaText "value")]

    it "lets an extra key override a default typed field" $ do
      let metadata =
            generateMetadata
              ( Map.fromList
                  [ ("source", MetaText "input")
                  , ("step", MetaInt 3)
                  ]
              )
      metadataSource metadata `shouldBe` Just SourceInput
      metadataStep metadata `shouldBe` Just 3
      metadataExtra metadata `shouldBe` Map.empty
