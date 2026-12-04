module LangGraph.Checkpoint.MemorySpec (spec) where

import Control.Concurrent.STM (readTVarIO)
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base (CheckpointSaver (..))
import LangGraph.Checkpoint.Memory
  ( MemorySaver (..)
  , MemoryState (..)
  , memoryCheckpointSaver
  , newMemorySaver
  )
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Checkpoint.Memory" $ do
  it "exposes the record through memoryCheckpointSaver from one TVar" $ do
    saver <- newMemorySaver defaultSerdeConfig
    let checkpointSaver :: CheckpointSaver Text
        checkpointSaver = memoryCheckpointSaver saver
    memorySerde saver `shouldBe` defaultSerdeConfig
    saverSerde checkpointSaver `shouldBe` defaultSerdeConfig
    state <- readTVarIO (memoryState saver)
    stateCheckpoints state `shouldBe` Map.empty
    stateWrites state `shouldBe` Map.empty
    stateBlobs state `shouldBe` Map.empty
