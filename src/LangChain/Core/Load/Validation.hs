-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The escape rule shared by the JSON writer and the reader.
--
-- A user dictionary escapes itself when it has an @lc@ key, or when its
-- only key is the escape marker. This keeps a plain dictionary from being
-- mistaken for a serialized constructor, following the Python
-- @_validation.py@ rule.
module LangChain.Core.Load.Validation
  ( lcEscapedKey
  , needsEscaping
  , escapeValue
  , unescapeValue
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)

-- | The key that marks a dictionary as escaped user data.
lcEscapedKey :: Text
lcEscapedKey = "__lc_escaped__"

-- | Whether a dictionary must be escaped before it is written.
--
-- A dictionary needs escaping when it holds an @lc@ key, because the reader
-- would otherwise treat it as a serialized object, or when its only key is
-- the escape marker itself, because the reader would otherwise unwrap it.
needsEscaping :: KeyMap Value -> Bool
needsEscaping objectValue =
  KeyMap.member "lc" objectValue
    || (KeyMap.size objectValue == 1 && KeyMap.member (Key.fromText lcEscapedKey) objectValue)

-- | Escape a user value recursively.
--
-- A dictionary that needs escaping is wrapped under the escape marker and
-- is not escaped again. Every other array and dictionary recurses, so a
-- constructor-shaped dictionary anywhere in user data is protected.
escapeValue :: Value -> Value
escapeValue value@(Object objectValue)
  | needsEscaping objectValue = object [Key.fromText lcEscapedKey .= value]
  | otherwise = Object (KeyMap.map escapeValue objectValue)
escapeValue (Array values) = Array (fmap escapeValue values)
escapeValue value = value

-- | Unwrap an escaped user value.
--
-- A dictionary whose only key is the escape marker yields its contents
-- unchanged; every other array and dictionary recurses.
unescapeValue :: Value -> Value
unescapeValue (Object objectValue)
  | KeyMap.size objectValue == 1
  , Just escaped <- KeyMap.lookup (Key.fromText lcEscapedKey) objectValue =
      escaped
  | otherwise = Object (KeyMap.map unescapeValue objectValue)
unescapeValue (Array values) = Array (fmap unescapeValue values)
unescapeValue value = value
