module LangGraph.PregelUmbrellaSpec (spec) where

import LangGraph.Pregel
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests that the umbrella gives each module of the superstep loop through one import.
spec :: Spec
spec = describe "LangGraph.Pregel" $ do
  it "re-exports the constants" $ do
    startChannel `shouldBe` "__start__"
    endChannel `shouldBe` "__end__"
    hiddenTag `shouldBe` "langsmith:hidden"
    nullTaskId `shouldBe` "00000000-0000-0000-0000-000000000000"
  it "re-exports the names of the IO, Algo, TaskStatus, Debug and Replay modules" $ do
    let _io = (readChannelValue, readChannels, mapCommand, mapInput, mapOutputValues, mapOutputUpdates)
        _algo = (applyWrites, prepareNextTasks, prepareExecutableTasks, scheduleTask, shouldInterrupt, localRead, increment, checkpointNullVersion, taskPathText, sanitizeUntrackedInSend)
        _status = (readTaskStatuses, tasksWithWrites)
        _debug = (mapDebugTasks, mapDebugTaskResults, mapDebugCheckpoint)
        _replay = replayCheckpoint
    (1 :: Int) `shouldBe` 1
  it "re-exports the loop and the graph operations" $ do
    let _loop = (withLoop, tick, afterTick, loopPutWrites, acceptPush, matchCachedWrites)
        _graph = (invoke, stream, getState, getStateHistory, updateState, bulkUpdateState)
    (1 :: Int) `shouldBe` 1
