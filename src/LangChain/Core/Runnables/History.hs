-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The message history of a runnable and the options that configure it.
--
-- Holds 'MessageHistory', the read/write/clear interface of a conversation store,
-- and 'HistoryOptions', the fields that drive how a runnable wraps a
-- 'MessageHistory' into a conversation-aware step. The message type is generic,
-- so this module builds before 'LangChain.Core.Messages' is part of the change;
-- a concrete store is instantiated over its message type once that module exists
-- (or over 'Data.Aeson.Value' for the value-based runnables).
module LangChain.Core.Runnables.History
  ( -- * A conversation store
    MessageHistory (..)
  , -- * The options of a history-wrapped runnable
    HistoryOptions (..)
  ) where

import Data.Text (Text)

-- | The read/write/clear interface of a conversation store.
--
-- A 'MessageHistory' holds the messages of one conversation and exposes three
-- operations: read the stored messages, append new messages, and clear the store.
-- The message type 'm' is generic so this module does not depend on
-- 'LangChain.Core.Messages', which is not part of this change; a concrete store
-- is built over an in-memory list, a database, or any other persistence, with
-- 'm' the type of its messages.
data MessageHistory m = MessageHistory
  { -- | Read the stored messages, in the order they were added.
    historyMessages :: IO [m]
  , -- | Append the messages to the store.
    historyAddMessages :: [m] -> IO ()
  , -- | Clear the store, removing every stored message.
    historyClear :: IO ()
  }

-- | The options that configure how a runnable wraps a 'MessageHistory' into a
-- conversation-aware step.
data HistoryOptions = HistoryOptions
  { -- | The configuration field that names the session, by default "session_id".
    historySessionField :: Text
  , -- | The configuration fields, by identifier, read from the configurable
    -- configuration and passed to the history factory.
    historyFields :: [Text]
  , -- | The key of the input that holds the new messages, when the input is a map.
    historyInputKey :: Maybe Text
  , -- | The key of the output that holds the new messages, when the output is a map.
    historyOutputKey :: Maybe Text
  , -- | The key of the input that holds the historical messages, when the input is
    -- a map and the history is placed under a separate key.
    historyMessagesKey :: Maybe Text
  }
  deriving stock (Eq, Show)
