-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The common message content: a text or an ordered list of content blocks.
--
-- A message stores its content in the two shapes Python allows. The text form
-- is one string; the block form is an ordered list of typed content blocks. The
-- JSON writer and reader keep the Python encoding, and 'messageText' reads the
-- content as one text.
module LangChain.Core.Messages.Base
  ( Content (..)
  , contentToValue
  , contentFromValue
  , messageText
  ) where

import Data.Aeson (Value (..))
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , TextContentBlock (..)
  , blocksFromValue
  , blocksToValue
  )

-- | The content of a message.
--
-- Python stores either a string or a list of strings and objects. The port
-- keeps the same two arms: a text, or an ordered list of content blocks.
data Content
  = TextContent !Text
  -- ^ A message whose content is one text.
  | BlockContent ![ContentBlock]
  -- ^ A message whose content is an ordered list of content blocks.
  deriving stock (Eq, Show)

-- | Write a content in the Python JSON form.
--
-- A text is written as a JSON string and a block list through 'blocksToValue'
-- as a JSON array.
contentToValue :: Content -> Value
contentToValue (TextContent text) = String text
contentToValue (BlockContent blocks) = blocksToValue blocks

-- | Read the Python JSON form of a content.
--
-- A JSON string becomes 'TextContent' and a JSON array is read through
-- 'blocksFromValue' into 'BlockContent'. Any other value is kept as an empty
-- text, because the message layer has no text to read from it.
contentFromValue :: Value -> Content
contentFromValue (String text) = TextContent text
contentFromValue value@(Array _) = BlockContent (blocksFromValue value)
contentFromValue _ = TextContent ""

-- | Read a content as one text.
--
-- A text content is returned unchanged. A block content joins the text of its
-- text blocks and ignores every other block.
messageText :: Content -> Text
messageText (TextContent text) = text
messageText (BlockContent blocks) = Text.concat (map blockText blocks)
  where
    blockText :: ContentBlock -> Text
    blockText (TextBlock block) = textBlockText block
    blockText (NonStandardBlock _) = ""
