module LangGraph.Channels.CheckpointSpec (spec) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import LangGraph.Channels.Checkpoint
  ( snapshotBumps
  , markBumpsSeen
  , versionsSeenWithoutBumps
  , typedValueTag
  , emptyCheckpoint
  , copyCheckpoint
  )
import LangGraph.Checkpoint.Base (Checkpoint (..), ChannelVersion (..))
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , defaultSerdeConfig
  , dumpsTyped
  , loadsTyped
  , withAllowedTags
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the @TypedValue@ serializer declared by the checkpoint
-- module.
spec :: Spec
spec = describe "LangGraph.Channels.Checkpoint" $ do
  describe "a TypedValue" $ do
    it "survives dumpsTyped then loadsTyped with the same tag and payload" $ do
      let value = TypedValue (TypeTag "int") (serdeEncode (42 :: Int))
          config = withAllowedTags (Set.singleton typedValueTag) defaultSerdeConfig
          typed = dumpsTyped value
      typedTag typed `shouldBe` typedValueTag
      (loadsTyped config typed :: Either SerdeError TypedValue) `shouldBe` Right value
  describe "an empty checkpoint" $ do
    it "has format version 4, empty maps and a copy that equals the original" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let copy = copyCheckpoint checkpoint
      checkpointVersion checkpoint `shouldBe` 4
      checkpointValues checkpoint `shouldBe` Map.empty
      checkpointChannelVersions checkpoint `shouldBe` Map.empty
      checkpointVersionsSeen checkpoint `shouldBe` Map.empty
      copy `shouldBe` checkpoint
  describe "snapshot bumps" $ do
    it "a bump is seen by the nodes that read the old version" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let checkpoint' = checkpoint
            { checkpointChannelVersions = Map.singleton "items" (VersionInt 3)
            , checkpointVersionsSeen = Map.singleton "writer" (Map.singleton "items" (VersionInt 3))
            }
          bumped =
            markBumpsSeen
              checkpoint'
              (Map.singleton "items" (VersionInt 4))
              (Map.singleton "items" (Set.singleton "writer"))
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "writer"
            (Map.fromList [("items", VersionInt 4), (snapshotBumps, VersionInt 3)])
      versionsSeenWithoutBumps bumped
        `shouldBe` Map.singleton "writer" (Map.singleton "items" (VersionInt 3))
    it "a bump from no version reaches the subscribers that never ran" $ do
      checkpoint <- emptyCheckpoint :: IO (Checkpoint TypedValue)
      let bumped =
            markBumpsSeen
              checkpoint
              (Map.singleton "items" (VersionInt 1))
              (Map.singleton "items" (Set.singleton "reader"))
      checkpointVersionsSeen bumped
        `shouldBe`
          Map.singleton "reader"
            (Map.fromList [("items", VersionInt 1), (snapshotBumps, VersionInt 1)])
      versionsSeenWithoutBumps bumped `shouldBe` Map.empty
