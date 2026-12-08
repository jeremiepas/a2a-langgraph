-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# OPTIONS_GHC -Wno-dodgy-exports -Wno-duplicate-exports -Wno-unused-imports #-}
-- | The message layer of the library.
--
-- This umbrella module re-exports the common message record, the message and
-- chunk types, tool calls and usage metadata, the notification metadata, the
-- nested merge rules and the conversation utilities. The umbrella only
-- re-exports; the definitions live in the modules below it.
module LangChain.Core.Messages
  ( module LangChain.Core.Messages.AI
  , module LangChain.Core.Messages.Base
  , module LangChain.Core.Messages.Chat
  , module LangChain.Core.Messages.Function
  , module LangChain.Core.Messages.Human
  , module LangChain.Core.Messages.Merge
  , module LangChain.Core.Messages.Modifier
  , module LangChain.Core.Messages.Notification
  , module LangChain.Core.Messages.System
  , module LangChain.Core.Messages.Tool
  , module LangChain.Core.Messages.Types
  , module LangChain.Core.Messages.Usage
  , module LangChain.Core.Messages.Utils
  ) where

import LangChain.Core.Messages.AI
-- The tool status constructor is also named MessageError; keep it and hide the
-- base error type from the umbrella to avoid two exports of the same name.
-- The common-record field selectors below are hidden for the same reason: the
-- 'Types' accessors read the same fields from the union and carry the names the
-- graph layer uses. The tool call and the tool status are likewise taken from
-- 'Types', which re-exports them, so an importer of this umbrella sees one set
-- of names that the state-graph layer can adopt by changing only its import.
-- The chunk adapter is hidden from 'Utils' and taken from 'Types', where the
-- streaming layer can reach it beside the message and chunk sums.
import LangChain.Core.Messages.Base
  hiding
    ( MessageError
    , messageAdditionalKwargs
    , messageContent
    , messageFromJson
    , messageId
    , messageName
    , messageResponseMetadata
    , messageText
    )
import LangChain.Core.Messages.Chat
import LangChain.Core.Messages.Function
import LangChain.Core.Messages.Human
import LangChain.Core.Messages.Merge
import LangChain.Core.Messages.Modifier
import LangChain.Core.Messages.Notification
import LangChain.Core.Messages.System
import LangChain.Core.Messages.Tool
  hiding
    ( MessageStatus
    , ToolCall
    )
import LangChain.Core.Messages.Types
import LangChain.Core.Messages.Usage
import LangChain.Core.Messages.Utils
  hiding
    ( messageChunkToMessage
    )
