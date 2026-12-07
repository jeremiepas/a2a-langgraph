-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The notification metadata a message carries when the agent harness adds it.
--
-- A message the harness adds, such as a background task update or a middleware
-- tool result, is marked with a source and, optionally, the data of the
-- feature that added it. The markers are two keys of the message's additional
-- data: @lc_source@ holds the source text and @lc_data@ holds an object of
-- feature-specific fields. This module follows @messages/notification.py@.
module LangChain.Core.Messages.Notification
  ( NotificationMetadata (..)
  , NotificationMessage (..)
  , addNotificationMetadata
  , getNotificationMetadata
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Messages.Base (BaseMessage (..))
import LangChain.Core.Messages.Human (HumanMessage (..))
import LangChain.Core.Messages.Tool (ToolMessage (..))

-- | The additional-data key that holds the feature that added a message.
lcSourceKey :: Text
lcSourceKey = "lc_source"

-- | The additional-data key that holds the feature's fields.
lcDataKey :: Text
lcDataKey = "lc_data"

-- | Which feature added a message, and that feature's fields.
--
-- The source is the feature name, such as @async_subagent@. The data, when
-- present, is the object of fields the feature documents; it is left out when
-- the message carries no object under @lc_data@.
data NotificationMetadata = NotificationMetadata
  { notificationSource :: !Text
  -- ^ The feature that added the message.
  , notificationData :: !(Maybe (Map Text Value))
  -- ^ The feature's fields, absent when the message has none.
  }
  deriving stock (Eq, Show)

-- | A message that the notification helpers can mark and read.
--
-- Python restricts the marking function to a human or tool message, because
-- those are the messages the harness adds. The class exposes the common record
-- of such a message so the helpers can copy it and update its additional data
-- without changing the concrete type.
class NotificationMessage a where
  -- | Read the common fields of the message.
  notificationBaseMessage :: a -> BaseMessage

  -- | Replace the common fields of the message, keeping its concrete fields.
  withNotificationBaseMessage :: BaseMessage -> a -> a

-- | A human message can carry notification metadata.
instance NotificationMessage HumanMessage where
  notificationBaseMessage = humanMessageBase
  withNotificationBaseMessage base _ = HumanMessage base

-- | A tool message can carry notification metadata.
instance NotificationMessage ToolMessage where
  notificationBaseMessage = toolMessageBase
  withNotificationBaseMessage base message = message {toolMessageBase = base}

-- | Return a copy of a message marked as added by the agent harness.
--
-- The copy keeps the identifier and the content of the message. The source is
-- stored under @lc_source@ and, when data is given, an object with that data is
-- stored under @lc_data@. Any earlier @lc_data@ is removed first, and an earlier
-- @lc_source@ is replaced by the new source. The original message is not
-- changed.
addNotificationMetadata ::
  NotificationMessage a =>
  a ->
  Text ->
  Maybe (Map Text Value) ->
  a
addNotificationMetadata message source dataValue =
  withNotificationBaseMessage updated message
  where
    base = notificationBaseMessage message
    withoutData = Map.delete lcDataKey (messageAdditionalKwargs base)
    withSource = Map.insert lcSourceKey (String source) withoutData
    withData =
      case dataValue of
        Nothing -> withSource
        Just values -> Map.insert lcDataKey (objectValue values) withSource
    updated = base {messageAdditionalKwargs = withData}

-- | Return the notification metadata of a message.
--
-- The result is 'Nothing' when the message has no @lc_source@, or when the
-- value under that key is not text. The data is returned only when @lc_data@
-- holds an object; any other value under that key is left out.
getNotificationMetadata :: NotificationMessage a => a -> Maybe NotificationMetadata
getNotificationMetadata message =
  case Map.lookup lcSourceKey kwargs of
    Just (String source) ->
      Just
        NotificationMetadata
          { notificationSource = source
          , notificationData = readData
          }
    _ -> Nothing
  where
    kwargs = messageAdditionalKwargs (notificationBaseMessage message)
    readData =
      case Map.lookup lcDataKey kwargs of
        Just (Object values) ->
          Just
            ( Map.fromList
                [(Key.toText name, value) | (name, value) <- KeyMap.toList values]
            )
        _ -> Nothing

-- | Write feature fields as a JSON object.
objectValue :: Map Text Value -> Value
objectValue values =
  Object
    ( KeyMap.fromList
        [(Key.fromText name, value) | (name, value) <- Map.toList values]
    )
