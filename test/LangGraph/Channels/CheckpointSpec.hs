module LangGraph.Channels.CheckpointSpec (spec) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import LangGraph.Channels.Checkpoint (typedValueTag, emptyCheckpoint, copyCheckpoint)
import LangGraph.Checkpoint.Base (Checkpoint (..))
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
