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
  , newMemoryTaskStore
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.List (sortOn)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, decodeUtf8', encodeUtf8)
import Data.Time (UTCTime)
import Network.A2A.Types (Task (..), TaskState, TaskStatus (..), formatTimestamp, parseTimestamp)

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

-- | An in-memory task store: a 'TVar' of a map from a task identifier to the task. Writing a task
-- inserts it or replaces the task of the same identifier, and a listing sorts the matching tasks on
-- each call.
newMemoryTaskStore :: IO TaskStore
newMemoryTaskStore = do
  tasks <- newTVarIO (Map.empty :: Map Text Task)
  pure
    TaskStore
      { taskStorePut = \task ->
          atomically (modifyTVar' tasks (Map.insert (taskId task) task))
      , taskStoreGet = \identifier -> Map.lookup identifier <$> readTVarIO tasks
      , taskStoreList = listStoredTasks tasks
      , taskStoreDelete = \identifier -> atomically $ do
          stored <- readTVar tasks
          case Map.lookup identifier stored of
            Nothing -> pure False
            Just _ -> do
              writeTVar tasks (Map.delete identifier stored)
              pure True
      }

-- | List one page of the tasks a 'TVar' holds: filter, sort from the most recent status timestamp
-- to the oldest with the identifier as the tie-break, and resume after the cursor of the token.
listStoredTasks :: TVar (Map Text Task) -> TaskFilter -> Int -> Maybe Text -> IO (Either TaskStoreError TaskPage)
listStoredTasks tasks filterValue pageSize token
  | pageSize < 1 || pageSize > 100 = pure (Left (TaskPageSizeOutOfRange pageSize))
  | otherwise =
      case token of
        Nothing -> page Nothing
        Just "" -> page Nothing
        Just text ->
          case decodeCursor text of
            Left problem -> pure (Left problem)
            Right cursor -> page (Just cursor)
  where
    page cursor = do
      stored <- Map.elems <$> readTVarIO tasks
      let matching = filter (matchesFilter filterValue) stored
          ordered = sortOn sortKey matching
          remaining = case cursor of
            Nothing -> ordered
            Just key -> dropWhile ((<= key) . sortKey) ordered
          (chosen, rest) = splitAt pageSize remaining
          nextToken = case (rest, lastOf chosen) of
            ([], _) -> ""
            (_, Nothing) -> ""
            (_, Just lastTask) -> encodeCursor (sortKey lastTask)
      pure (Right (TaskPage chosen nextToken (length matching)))

-- | Whether a task passes every condition of a filter.
matchesFilter :: TaskFilter -> Task -> Bool
matchesFilter filterValue task =
  contextMatches && stateMatches && timestampMatches
  where
    status = taskStatus task
    contextMatches = case filterContextId filterValue of
      Nothing -> True
      Just context -> taskContextId task == Just context
    stateMatches = maybe True (== statusState status) (filterState filterValue)
    timestampMatches = case filterStatusTimestampAfter filterValue of
      Nothing -> True
      Just after -> maybe False (>= after) (statusTimestamp status)

-- | The total order of a listing: the status timestamp descending, then the identifier ascending.
sortKey :: Task -> (Down (Maybe UTCTime), Text)
sortKey task = (Down (statusTimestamp (taskStatus task)), taskId task)

-- | The last element of a list, when there is one.
lastOf :: [a] -> Maybe a
lastOf = List.foldl' (\_ value -> Just value) Nothing

-- | The token of the next page: the sort key of the last task of this page, base64url-encoded.
encodeCursor :: (Down (Maybe UTCTime), Text) -> Text
encodeCursor (Down timestamp, identifier) =
  base64UrlEncode (encodeUtf8 (maybe "" formatTimestamp timestamp <> "\n" <> identifier))

-- | The sort key a page token names, or the refusal of a token the store did not issue. Only the
-- canonical base64url encoding of a sort key counts as a token of this store, so an arbitrary text
-- that happens to decode to a sort key is refused.
decodeCursor :: Text -> Either TaskStoreError (Down (Maybe UTCTime), Text)
decodeCursor token = do
  bytes <- maybe (Left (TaskBadPageToken token)) Right (decodeBase64Url token)
  text <- case decodeUtf8' bytes of
    Left _ -> Left (TaskBadPageToken token)
    Right decoded -> Right decoded
  let (timestampText, rest) = T.breakOn "\n" text
  timestamp <- case (T.null timestampText, T.null rest) of
    (True, False) -> Right Nothing
    (False, False) ->
      maybe (Left (TaskBadPageToken token)) (Right . Just) (parseTimestamp timestampText)
    _ -> Left (TaskBadPageToken token)
  let cursor = (Down timestamp, T.drop 1 rest)
  if encodeCursor cursor == token
    then Right cursor
    else Left (TaskBadPageToken token)

-- | The URL-safe alphabet of base64, without padding.
base64UrlEncode :: ByteString -> Text
base64UrlEncode bytes =
  T.dropWhileEnd (== '=') (T.map toUrl (decodeUtf8 (Base64.encode bytes)))
  where
    toUrl character = case character of
      '+' -> '-'
      '/' -> '_'
      other -> other

-- | The bytes of a base64url text, with or without padding.
decodeBase64Url :: Text -> Maybe ByteString
decodeBase64Url text =
  let standard = T.map fromUrl text
      padded = standard <> T.replicate ((4 - T.length standard `mod` 4) `mod` 4) "="
   in either (const Nothing) Just (Base64.decode (encodeUtf8 padded))
  where
    fromUrl character = case character of
      '-' -> '+'
      '_' -> '/'
      other -> other
