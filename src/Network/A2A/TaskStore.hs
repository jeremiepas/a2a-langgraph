-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The task store of the Agent2Agent (A2A) protocol and its in-memory implementation.
module Network.A2A.TaskStore
  ( -- * Filters and pages
    TaskFilter (..)
  , TaskPage (..)

    -- * Errors
  , TaskStoreError (..)

    -- * The store
  , TaskStore (..)
  ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Network.A2A.Types (Task, TaskState)

-- | Which tasks a listing keeps: a conjunction of a context identifier, a state and a status
-- timestamp. An absent field does not narrow the listing.
data TaskFilter = TaskFilter
  { filterContextId :: Maybe Text
  -- ^ Only the tasks of that conversation.
  , filterState :: Maybe TaskState
  -- ^ Only the tasks in that state.
  , filterStatusTimestampAfter :: Maybe UTCTime
  -- ^ Only the tasks whose status is at least that recent.
  }
  deriving stock (Eq, Show)

-- | One page of a listing: its tasks, the token of the next page and how many tasks match over all
-- pages.
data TaskPage = TaskPage
  { pageTasks :: [Task]
  -- ^ The tasks of the page, from the most recently updated to the oldest.
  , pageNextToken :: Text
  -- ^ The token of the next page; empty on the last page.
  , pageTotalSize :: Int
  -- ^ How many tasks match the filter, before paging.
  }
  deriving stock (Eq, Show)

-- | Why a listing failed.
data TaskStoreError
  = -- | The page size is outside the range @1@ to @100@; the number is the one that was asked for.
    TaskPageSizeOutOfRange Int
  | -- | The page token is not one the store issued.
    TaskBadPageToken Text
  deriving stock (Eq, Show)

-- | The operations of a task store, over 'IO'. A write inserts a task or replaces the task of the
-- same identifier, and a listing returns a page of the tasks that match a filter.
data TaskStore = TaskStore
  { taskStorePut :: Task -> IO ()
  -- ^ Write a task, inserting it or replacing the task of the same identifier.
  , taskStoreGet :: Text -> IO (Maybe Task)
  -- ^ Read the task of that identifier; 'Nothing' when the store holds none.
  , taskStoreList :: TaskFilter -> Int -> Maybe Text -> IO (Either TaskStoreError TaskPage)
  -- ^ List a page of the tasks that match the filter, with a page size and a page token.
  , taskStoreDelete :: Text -> IO Bool
  -- ^ Delete the task of that identifier; 'True' when the store held it.
  }
