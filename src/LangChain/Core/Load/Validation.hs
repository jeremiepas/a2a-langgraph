-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The shared validation rules: escaping and unescaping of user dictionaries
-- that look like the object format, and the Jinja2 template refusal used by the
-- default constructor-argument validator.
module LangChain.Core.Load.Validation
  ( lcEscapedKey
  , needsEscaping
  , escapeValue
  , unescapeValue
  , isEscapedWrapper
  , jinja2ErrorMessage
  , isBlockedTemplateFormat
  ) where

import Data.Aeson (Object, Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)

-- | The sentinel key that marks a user dictionary escaped during serialization,
-- mirroring @_LC_ESCAPED_KEY@.
lcEscapedKey :: Text
lcEscapedKey = "__lc_escaped__"

-- | Whether a plain dictionary needs escaping because it could be confused
-- with a LangChain object.
--
-- A dictionary needs escaping when it has an @lc@ key, or when its only key is
-- 'lcEscapedKey' and it could otherwise be mistaken for an escaped dictionary.
needsEscaping :: Object -> Bool
needsEscaping value =
  KeyMap.member lcKey value
    || (KeyMap.size value == 1 && KeyMap.member escapedKey value)
  where
    lcKey = Key.fromText "lc"
    escapedKey = Key.fromText lcEscapedKey

-- | Escape a JSON value, wrapping every plain dictionary that needs escaping as
-- @{"__lc_escaped__": <original>}@.
--
-- A dictionary that is already an escaped wrapper is returned unchanged, so the
-- rule is idempotent and a second pass never double-escapes a wrapped
-- dictionary. A wrapped dictionary is not recursed into, because its contents
-- are user data that must be returned unchanged on read. An ordinary dictionary
-- and a list recurse into their values, so a nested dictionary is escaped in
-- turn.
escapeValue :: Value -> Value
escapeValue = \case
  Object value
    | isEscapedWrapper value -> Object value
    | needsEscaping value ->
        object [Key.fromText lcEscapedKey .= Object value]
    | otherwise -> Object (fmap escapeValue value)
  Array values -> Array (fmap escapeValue values)
  value -> value

-- | Unescape a JSON value, unwrapping every escaped dictionary and returning its
-- contents as plain data.
--
-- Only a dictionary that is an escaped wrapper (its only key is 'lcEscapedKey'
-- and the wrapped value is an object) is unwrapped, so a bare dictionary whose
-- only key happens to be 'lcEscapedKey' is read as data. The contents of an
-- escaped dictionary are returned as-is and are not recursed into, so a nested
-- escape key stays part of the user's data. An ordinary dictionary and a list
-- recurse into their values to find any nested escape markers.
unescapeValue :: Value -> Value
unescapeValue = \case
  Object value
    | isEscapedWrapper value ->
        maybe (Object value) id (KeyMap.lookup escapedKey value)
    | otherwise -> Object (fmap unescapeValue value)
  Array values -> Array (fmap unescapeValue values)
  value -> value
  where
    escapedKey = Key.fromText lcEscapedKey

-- | Whether a dictionary is already an escaped wrapper: its only key is
-- 'lcEscapedKey' and the wrapped value is an object.
--
-- Requiring the wrapped value to be an object distinguishes a dictionary the
-- writer escaped from a bare user dictionary whose only key happens to be
-- 'lcEscapedKey'. The bare form still needs escaping once (see
-- 'needsEscaping'), but is not mistaken for an already escaped dictionary, so
-- the escape rule is idempotent.
isEscapedWrapper :: Object -> Bool
isEscapedWrapper value =
  case KeyMap.toList value of
    [(key, Object _)] -> key == Key.fromText lcEscapedKey
    _ -> False

-- | The message the default validator returns when it refuses a Jinja2
-- template, mirroring @_block_jinja2_templates@.
jinja2ErrorMessage :: Text
jinja2ErrorMessage =
  "Jinja2 templates are not allowed during deserialization for security \
  \reasons. Use 'f-string' template format instead, or explicitly allow \
  \jinja2 by providing a custom init_validator."

-- | Whether a @template_format@ value must be refused by the default
-- validator.
--
-- Only @jinja2@ is refused: the Python @_block_jinja2_templates@ blocks that
-- one format and leaves @f-string@ and every other format to the caller's
-- type, so a caller-defined type that carries the same constructor argument is
-- protected as well.
isBlockedTemplateFormat :: Maybe Text -> Bool
isBlockedTemplateFormat (Just "jinja2") = True
isBlockedTemplateFormat _ = False
