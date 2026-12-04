-- | The tests of the data model of the Agent2Agent (A2A) protocol.
module Network.A2A.TypesSpec (spec) where

import Data.Text (Text)
import Network.A2A.Types
  ( Role (..)
  , TaskState (..)
  , isInterrupted
  , isTerminal
  , roleName
  , taskStateFromName
  , taskStateName
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the task state and role enumerations.
spec :: Spec
spec = describe "Network.A2A.Types" $ do
  it "names the nine task states and reads each name back" $ do
    let states =
          [ TaskStateUnspecified
          , TaskSubmitted
          , TaskWorking
          , TaskCompleted
          , TaskFailed
          , TaskCanceled
          , TaskInputRequired
          , TaskRejected
          , TaskAuthRequired
          ]
        names :: [Text]
        names =
          [ "TASK_STATE_UNSPECIFIED"
          , "TASK_STATE_SUBMITTED"
          , "TASK_STATE_WORKING"
          , "TASK_STATE_COMPLETED"
          , "TASK_STATE_FAILED"
          , "TASK_STATE_CANCELED"
          , "TASK_STATE_INPUT_REQUIRED"
          , "TASK_STATE_REJECTED"
          , "TASK_STATE_AUTH_REQUIRED"
          ]
    map taskStateName states `shouldBe` names
    map taskStateFromName names `shouldBe` map Just states

  it "refuses an unknown task state name" $
    taskStateFromName "TASK_STATE_DONE" `shouldBe` Nothing

  it "names the three roles" $
    map roleName [RoleUnspecified, RoleUser, RoleAgent]
      `shouldBe` ["ROLE_UNSPECIFIED", "ROLE_USER", "ROLE_AGENT"]

  it "classifies completed, failed, canceled and rejected as terminal and input-required and auth-required as interrupted" $ do
    map isTerminal [TaskCompleted, TaskFailed, TaskCanceled, TaskRejected]
      `shouldBe` [True, True, True, True]
    map isInterrupted [TaskInputRequired, TaskAuthRequired]
      `shouldBe` [True, True]
    map (\state -> (isTerminal state, isInterrupted state)) [TaskStateUnspecified, TaskSubmitted, TaskWorking]
      `shouldBe` [(False, False), (False, False), (False, False)]
    map isInterrupted [TaskCompleted, TaskFailed, TaskCanceled, TaskRejected]
      `shouldBe` [False, False, False, False]
    map isTerminal [TaskInputRequired, TaskAuthRequired]
      `shouldBe` [False, False]
