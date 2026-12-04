-- | The tests of the task store of the Agent2Agent (A2A) protocol.
module Network.A2A.TaskStoreSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Network.A2A.TaskStore (TaskFilter (..), TaskPage (..), TaskStore (..))
import Network.A2A.Types (Task (..), TaskState (..), TaskStatus (..))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A task of the context @c1@ in the given state, without artifacts or history.
sampleTask :: Text -> TaskState -> Task
sampleTask identifier state =
  Task
    { taskId = identifier
    , taskContextId = Just "c1"
    , taskStatus = TaskStatus state Nothing Nothing
    , taskArtifacts = Nothing
    , taskHistory = Nothing
    , taskMetadata = Nothing
    }

-- | The tests of the task store interface.
spec :: Spec
spec = describe "Network.A2A.TaskStore" $ do
  it "records the filter, page size and token of each store call" $ do
    puts <- newIORef []
    gets <- newIORef []
    lists <- newIORef []
    deletes <- newIORef []
    let task = sampleTask "t1" TaskWorking
        page = TaskPage [] "" 0
        timestamp = UTCTime (fromGregorian 2024 3 15) (secondsToDiffTime (10 * 3600 + 15 * 60))
        listFilter = TaskFilter (Just "c1") (Just TaskWorking) (Just timestamp)
        store =
          TaskStore
            { taskStorePut = \written -> modifyIORef' puts (written :)
            , taskStoreGet = \identifier -> do
                modifyIORef' gets (identifier :)
                pure (Just task)
            , taskStoreList = \filterValue pageSize token -> do
                modifyIORef' lists ((filterValue, pageSize, token) :)
                pure (Right page)
            , taskStoreDelete = \identifier -> do
                modifyIORef' deletes (identifier :)
                pure True
            }
    taskStorePut store task
    found <- taskStoreGet store "t1"
    listed <- taskStoreList store listFilter 2 (Just "next-page")
    removed <- taskStoreDelete store "t2"
    putCalls <- readIORef puts
    getCalls <- readIORef gets
    listCalls <- readIORef lists
    deleteCalls <- readIORef deletes
    putCalls `shouldBe` [task]
    getCalls `shouldBe` ["t1"]
    listCalls `shouldBe` [(listFilter, 2, Just "next-page")]
    deleteCalls `shouldBe` ["t2"]
    found `shouldBe` Just task
    listed `shouldBe` Right page
    removed `shouldBe` True
