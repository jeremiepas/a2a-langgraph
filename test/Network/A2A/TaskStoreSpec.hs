-- | The tests of the task store of the Agent2Agent (A2A) protocol.
module Network.A2A.TaskStoreSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Network.A2A.TaskStore
  ( TaskFilter (..)
  , TaskPage (..)
  , TaskStore (..)
  , TaskStoreError (..)
  , newMemoryTaskStore
  )
import Network.A2A.Types (Task (..), TaskState (..), TaskStatus (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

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

-- | A task of the given context in the given state, updated at the given time.
taskAt :: Text -> Text -> TaskState -> UTCTime -> Task
taskAt identifier context state timestamp =
  Task
    { taskId = identifier
    , taskContextId = Just context
    , taskStatus = TaskStatus state Nothing (Just timestamp)
    , taskArtifacts = Nothing
    , taskHistory = Nothing
    , taskMetadata = Nothing
    }

-- | A UTC time on 15 March 2024, at the given whole hour.
at :: Integer -> UTCTime
at hours =
  UTCTime (fromGregorian 2024 3 15) (secondsToDiffTime (fromIntegral hours * 3600))

-- | The page of a listing the test expects to succeed.
expectPage :: Either TaskStoreError TaskPage -> IO TaskPage
expectPage result = case result of
  Left problem -> expectationFailure ("unexpected store error: " <> show problem) >> pure (TaskPage [] "" 0)
  Right page -> pure page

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

  it "reads and deletes a task" $ do
    store <- newMemoryTaskStore
    let task = sampleTask "t1" TaskWorking
    taskStorePut store task
    found <- taskStoreGet store "t1"
    removed <- taskStoreDelete store "t1"
    missing <- taskStoreGet store "t1"
    removedAgain <- taskStoreDelete store "t1"
    found `shouldBe` Just task
    removed `shouldBe` True
    missing `shouldBe` Nothing
    removedAgain `shouldBe` False

  it "A write replaces the task of the same identifier: replaces a task of the same identifier" $ do
    store <- newMemoryTaskStore
    let working = sampleTask "t1" TaskWorking
        completed = sampleTask "t1" TaskCompleted
    taskStorePut store working
    taskStorePut store completed
    found <- taskStoreGet store "t1"
    listed <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 10 Nothing
    found `shouldBe` Just completed
    page <- expectPage listed
    pageTasks page `shouldBe` [completed]

  it "filters on the context and the state in descending timestamp order" $ do
    store <- newMemoryTaskStore
    mapM_
      (taskStorePut store)
      [ taskAt "t1" "c1" TaskWorking (at 10)
      , taskAt "t2" "c1" TaskWorking (at 11)
      , taskAt "t3" "c1" TaskCompleted (at 12)
      , taskAt "t4" "c2" TaskWorking (at 13)
      , taskAt "t5" "c2" TaskCompleted (at 14)
      ]
    listed <- taskStoreList store (TaskFilter (Just "c1") (Just TaskWorking) Nothing) 10 Nothing
    page <- expectPage listed
    map taskId (pageTasks page) `shouldBe` ["t2", "t1"]
    pageTotalSize page `shouldBe` 2
    pageNextToken page `shouldBe` ""

  it "The total counts the matches before paging: counts matches before paging" $ do
    store <- newMemoryTaskStore
    mapM_
      (taskStorePut store)
      [ taskAt "t1" "c1" TaskWorking (at 10)
      , taskAt "t2" "c1" TaskWorking (at 11)
      , taskAt "t3" "c1" TaskCompleted (at 12)
      , taskAt "t4" "c1" TaskCompleted (at 13)
      , taskAt "t5" "c1" TaskCompleted (at 14)
      ]
    listed <- taskStoreList store (TaskFilter Nothing (Just TaskWorking) Nothing) 1 Nothing
    page <- expectPage listed
    map taskId (pageTasks page) `shouldBe` ["t2"]
    pageTotalSize page `shouldBe` 2
    T.null (pageNextToken page) `shouldBe` False

  it "A cursor survives a write between two pages: keeps the cursor stable when a newer task is written between pages" $ do
    store <- newMemoryTaskStore
    mapM_
      (taskStorePut store)
      [ taskAt "t1" "c1" TaskWorking (at 10)
      , taskAt "t2" "c1" TaskWorking (at 11)
      , taskAt "t3" "c1" TaskWorking (at 12)
      , taskAt "t4" "c1" TaskWorking (at 13)
      , taskAt "t5" "c1" TaskWorking (at 14)
      ]
    first <- expectPage =<< taskStoreList store (TaskFilter Nothing Nothing Nothing) 2 Nothing
    map taskId (pageTasks first) `shouldBe` ["t5", "t4"]
    T.null (pageNextToken first) `shouldBe` False
    taskStorePut store (taskAt "t6" "c1" TaskWorking (at 15))
    second <-
      expectPage
        =<< taskStoreList store (TaskFilter Nothing Nothing Nothing) 3 (Just (pageNextToken first))
    map taskId (pageTasks second) `shouldBe` ["t3", "t2", "t1"]
    pageNextToken second `shouldBe` ""
    pageTotalSize second `shouldBe` 6
    fresh <- expectPage =<< taskStoreList store (TaskFilter Nothing Nothing Nothing) 10 Nothing
    map taskId (pageTasks fresh) `shouldBe` ["t6", "t5", "t4", "t3", "t2", "t1"]

  it "A page size outside the range is refused: refuses a page size of 0 or 101" $ do
    store <- newMemoryTaskStore
    taskStorePut store (sampleTask "t1" TaskWorking)
    below <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 0 Nothing
    above <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 101 Nothing
    below `shouldBe` Left (TaskPageSizeOutOfRange 0)
    above `shouldBe` Left (TaskPageSizeOutOfRange 101)

  it "refuses a token it did not issue" $ do
    store <- newMemoryTaskStore
    taskStorePut store (sampleTask "t1" TaskWorking)
    refused <- taskStoreList store (TaskFilter Nothing Nothing Nothing) 10 (Just "not-a-token")
    refused `shouldBe` Left (TaskBadPageToken "not-a-token")
