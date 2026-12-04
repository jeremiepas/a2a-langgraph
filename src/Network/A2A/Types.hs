-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The data model of the Agent2Agent (A2A) protocol.
module Network.A2A.Types
  ( -- * Task state
    TaskState (..)
  , taskStateName
  , taskStateFromName
  , isTerminal
  , isInterrupted

    -- * Role
  , Role (..)
  , roleName
  ) where

import Data.Text (Text)

-- | The state of a task, as named by the protocol.
data TaskState
  = -- | The state the protocol reserves for an unset value.
    TaskStateUnspecified
  | -- | The task has been submitted but has not started.
    TaskSubmitted
  | -- | The task is being worked on.
    TaskWorking
  | -- | The task has finished successfully.
    TaskCompleted
  | -- | The task has failed.
    TaskFailed
  | -- | The task has been canceled.
    TaskCanceled
  | -- | The task waits for the caller to provide input.
    TaskInputRequired
  | -- | The task has been rejected.
    TaskRejected
  | -- | The task waits for the caller to authenticate.
    TaskAuthRequired
  deriving stock (Eq, Show)

-- | The protocol name of a task state, such as @TASK_STATE_WORKING@.
taskStateName :: TaskState -> Text
taskStateName = \case
  TaskStateUnspecified -> "TASK_STATE_UNSPECIFIED"
  TaskSubmitted -> "TASK_STATE_SUBMITTED"
  TaskWorking -> "TASK_STATE_WORKING"
  TaskCompleted -> "TASK_STATE_COMPLETED"
  TaskFailed -> "TASK_STATE_FAILED"
  TaskCanceled -> "TASK_STATE_CANCELED"
  TaskInputRequired -> "TASK_STATE_INPUT_REQUIRED"
  TaskRejected -> "TASK_STATE_REJECTED"
  TaskAuthRequired -> "TASK_STATE_AUTH_REQUIRED"

-- | The task state a protocol name stands for, or 'Nothing' when the name is not one the protocol
-- defines. An unknown name is refused rather than read as 'TaskStateUnspecified'.
taskStateFromName :: Text -> Maybe TaskState
taskStateFromName = \case
  "TASK_STATE_UNSPECIFIED" -> Just TaskStateUnspecified
  "TASK_STATE_SUBMITTED" -> Just TaskSubmitted
  "TASK_STATE_WORKING" -> Just TaskWorking
  "TASK_STATE_COMPLETED" -> Just TaskCompleted
  "TASK_STATE_FAILED" -> Just TaskFailed
  "TASK_STATE_CANCELED" -> Just TaskCanceled
  "TASK_STATE_INPUT_REQUIRED" -> Just TaskInputRequired
  "TASK_STATE_REJECTED" -> Just TaskRejected
  "TASK_STATE_AUTH_REQUIRED" -> Just TaskAuthRequired
  _ -> Nothing

-- | Whether a task in this state has finished: completed, failed, canceled and rejected are
-- terminal, and every other state is not.
isTerminal :: TaskState -> Bool
isTerminal = \case
  TaskCompleted -> True
  TaskFailed -> True
  TaskCanceled -> True
  TaskRejected -> True
  _ -> False

-- | Whether a task in this state waits for the caller: input-required and auth-required are
-- interrupted, and every other state is not.
isInterrupted :: TaskState -> Bool
isInterrupted = \case
  TaskInputRequired -> True
  TaskAuthRequired -> True
  _ -> False

-- | The role of the sender of a message, as named by the protocol.
data Role
  = -- | The role the protocol reserves for an unset value.
    RoleUnspecified
  | -- | The caller, the user of the agent.
    RoleUser
  | -- | The agent.
    RoleAgent
  deriving stock (Eq, Show)

-- | The protocol name of a role, such as @ROLE_USER@.
roleName :: Role -> Text
roleName = \case
  RoleUnspecified -> "ROLE_UNSPECIFIED"
  RoleUser -> "ROLE_USER"
  RoleAgent -> "ROLE_AGENT"
