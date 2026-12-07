-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The fake chat models for tests.
--
-- This module ports the re-export surface of
-- @libs/core/langchain_core/language_models/fake_chat_models.py@ as exposed by
-- @libs/core/langchain_core/language_models/__init__.py@. The models themselves
-- are defined by 'LangChain.Core.Callbacks.FakeModels'; this module only
-- exposes them under the language-model namespace.
module LangChain.Core.LanguageModels.Fake
  ( FakeListChatModelError
    -- ^ The failure raised by a fake list model at a chosen streamed piece.
  , FakeListModelOptions (..)
    -- ^ The delay and the failure piece of a fake list model stream.
  , defaultFakeListModelOptions
    -- ^ The stream options with no delay and no failure.
  , FakeMessagesListModel
    -- ^ A fake model holding a list of messages.
  , newFakeMessagesListModel
    -- ^ Build a fake model that cycles through a message list.
  , FakeListModel
    -- ^ A fake model holding a list of texts.
  , newFakeListModel
    -- ^ Build a fake model that cycles through a text list and can stream it.
  , newFakeListModelWith
    -- ^ Build a fake list model with a configured stream delay and failure.
  , FakeChatModel
    -- ^ The fake model that always answers @fake response@.
  , fakeChatModel
    -- ^ The constant fake chat model.
  , GenericFakeChatModel
    -- ^ A fake model that consumes an IO message producer.
  , genericFakeChatModel
    -- ^ Build a fake model from an IO message producer.
  , ParrotFakeChatModel
    -- ^ The fake model that returns the last input message.
  , parrotFakeChatModel
    -- ^ The constant parrot fake chat model.
  ) where

import LangChain.Core.Callbacks.FakeModels
  ( FakeChatModel
  , FakeListChatModelError
  , FakeListModel
  , FakeListModelOptions (..)
  , FakeMessagesListModel
  , GenericFakeChatModel
  , ParrotFakeChatModel
  , defaultFakeListModelOptions
  , fakeChatModel
  , genericFakeChatModel
  , newFakeListModel
  , newFakeListModelWith
  , newFakeMessagesListModel
  , parrotFakeChatModel
  )
