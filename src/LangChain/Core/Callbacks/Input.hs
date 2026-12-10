-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The colour and print helpers of the callback layer.
--
-- 'getColorMapping' maps item names to the five colours @blue@, @yellow@,
-- @pink@, @green@ and @red@ in that order and repeats them from the first;
-- an excluded colour is skipped and excluding all five fails with
-- 'NoColorAvailable'. 'getColoredText' wraps a text in the escape sequence of
-- its colour and in bold, 'getBoldedText' wraps a text in the bold escape
-- sequence, and 'printText' writes a text and its end text to a handle and
-- flushes it when the handle is not standard output.
module LangChain.Core.Callbacks.Input
  ( getColorMapping
  -- ^ Map item names to colour names, repeating the colours in order.
  , getColoredText
  -- ^ Wrap a text in the escape sequence of its colour and in bold.
  , getBoldedText
  -- ^ Wrap a text in the bold escape sequence.
  , printText
  -- ^ Write a text and an end text to a handle with an optional colour.
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.IO as TextIO
import LangChain.Core.Callbacks.Base (CallbackError (..))
import System.IO (Handle, hFlush, stdout)

-- | The five colours in the order the mapping repeats them.
colorOrder :: [Text]
colorOrder = ["blue", "yellow", "pink", "green", "red"]

-- | The escape code of each colour, following @utils/input.py@.
colorCodes :: Map Text Text
colorCodes =
  Map.fromList
    [ ("blue", "36;1")
    , ("yellow", "33;1")
    , ("pink", "38;5;200")
    , ("green", "32;1")
    , ("red", "31;1")
    ]

-- | Map item names to the colours of this layer.
--
-- The five colours are taken in the order @blue@, @yellow@, @pink@, @green@
-- and @red@ and repeat from @blue@ after the fifth item. A colour named in the
-- exclusion list is skipped. When every colour is excluded the mapping fails
-- with 'NoColorAvailable'.
getColorMapping :: [Text] -> Maybe [Text] -> Either CallbackError (Map Text Text)
getColorMapping items excluded =
  case filter isAvailable colorOrder of
    [] -> Left NoColorAvailable
    colors -> Right (Map.fromList (zip items (cycle colors)))
  where
    excludedColors = case excluded of
      Nothing -> []
      Just colors -> colors
    isAvailable color = color `notElem` excludedColors

-- | Wrap a text in the escape sequence of its colour and in bold.
--
-- An unknown colour leaves the text unchanged.
getColoredText :: Text -> Text -> Text
getColoredText text color =
  case Map.lookup color colorCodes of
    Nothing -> text
    Just code -> "\ESC[" <> code <> "m\ESC[1;3m" <> text <> "\ESC[0m"

-- | Wrap a text in the bold escape sequence.
getBoldedText :: Text -> Text
getBoldedText text = "\ESC[1m" <> text <> "\ESC[0m"

-- | Write a text and an end text to a handle.
--
-- A colour wraps the text with 'getColoredText'; without one the text is
-- written plainly. The end text follows the text. The handle is flushed after
-- the write unless it is standard output.
printText :: Handle -> Maybe Text -> Text -> Text -> IO ()
printText handle color text end = do
  TextIO.hPutStr handle (rendered <> end)
  if handle == stdout
    then pure ()
    else hFlush handle
  where
    rendered = case color of
      Nothing -> text
      Just name -> getColoredText text name
