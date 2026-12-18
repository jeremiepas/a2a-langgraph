module LangGraph.Pregel.LoopSpec (spec) where

import Data.Map qualified as Map
import LangGraph.Channels.Checkpoint (emptyCheckpoint)
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , CheckpointSource (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  )
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Pregel.Loop
import LangGraph.Types (Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the checkpoint-driven loop.
spec :: Spec
spec = describe "LangGraph.Pregel.Loop" $
  describe "withLoop" $ do
    it "starts from an empty checkpoint when the thread has none" $ do
      saver <- newSaver
      withLoop (LoopOptions saver (rootConfig (ThreadId "none"))) $ \loop -> do
        values <- checkpointValues <$> loopCheckpoint loop
        values `shouldBe` Map.empty
        loopStep loop >>= (`shouldBe` (-1))
        loopStatus loop >>= (`shouldBe` StatusInput)
        loopTasks loop >>= (`shouldBe` [])
        loopOutput loop >>= (`shouldBe` Nothing)
        loopCheckpointNs loop `shouldBe` CheckpointNamespace ""
    it "loads the latest checkpoint without an identifier and the addressed one with it" $ do
      saver <- newSaver
      first <- store saver 0
      second <- store saver 1
      let thread = rootConfig (ThreadId "t")
      withLoop (LoopOptions saver thread) $ \loop -> do
        latest <- loopCheckpoint loop
        checkpointId latest `shouldBe` checkpointId second
        loopStep loop >>= (`shouldBe` 2)
      withLoop (LoopOptions saver thread {configCheckpoint = Just (checkpointId first)}) $ \loop -> do
        addressed <- loopCheckpoint loop
        checkpointId addressed `shouldBe` checkpointId first
        loopStep loop >>= (`shouldBe` 1)
        meta <- loopMetadata loop
        metadataStep meta `shouldBe` Just 0
  where
    newSaver :: IO (CheckpointSaver Value)
    newSaver = memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig
    store saver step = do
      checkpoint <- emptyCheckpoint
      let metadata =
            CheckpointMetadata
              { metadataSource = Just SourceLoop
              , metadataStep = Just step
              , metadataParents = Map.empty
              , metadataRunId = Nothing
              , metadataCountersSinceDeltaSnapshot = Map.empty
              , metadataExtra = Map.empty
              }
      result <- saverPut saver (rootConfig (ThreadId "t")) checkpoint metadata Map.empty
      case result of
        Left failure -> expectationFailure (show failure) >> pure checkpoint
        Right _ -> pure checkpoint
