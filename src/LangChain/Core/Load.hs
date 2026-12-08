-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The JSON writer of the LangChain serialization format.
--
-- This module carries the part of @LangChain.Core.Load@ that the in-memory
-- vector store needs to save itself. A plain JSON value is written as it is,
-- with compact or two-space pretty printing; the envelope forms of the
-- serialization change are not needed by a store file.
module LangChain.Core.Load
  ( Dumpable (..)
  , DumpsOptions (..)
  , DumpError (..)
  , dumpd
  , dumps
  ) where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding

-- | A value that can be turned into JSON by the writer.
class Dumpable a where
  -- | The JSON value a Haskell value becomes.
  dumpValue :: a -> Value

-- | A JSON value is written unchanged.
instance Dumpable Value where
  dumpValue = id

-- | A list is written as a JSON array of its written elements.
instance Dumpable a => Dumpable [a] where
  dumpValue = Aeson.toJSON . map dumpValue

-- | A text-keyed map is written as a JSON object of its written values.
instance Dumpable a => Dumpable (Map Text a) where
  dumpValue = Aeson.toJSON . Map.map dumpValue

-- | Text is written as a JSON string.
instance Dumpable Text where
  dumpValue = Aeson.toJSON

-- | An integer is written as a JSON number.
instance Dumpable Int where
  dumpValue = Aeson.toJSON

-- | An integer is written as a JSON number.
instance Dumpable Integer where
  dumpValue = Aeson.toJSON

-- | A floating-point number is written as a JSON number.
instance Dumpable Double where
  dumpValue = Aeson.toJSON

-- | A boolean is written as a JSON boolean.
instance Dumpable Bool where
  dumpValue = Aeson.toJSON

-- | The options of the JSON writer.
data DumpsOptions = DumpsOptions
  { -- | Whether the text is pretty-printed over several lines.
    dumpsPretty :: !Bool
  , -- | The number of spaces of one indentation level when pretty-printing.
    dumpsIndent :: !Int
  , -- | Whether the keys of a JSON object are written in ascending order.
    dumpsSortKeys :: !Bool
  }
  deriving stock (Eq, Show)

-- | A failure of the JSON writer.
newtype DumpError
  = -- | The value could not be written as JSON, carrying the reason.
    DumpNotJson Text
  deriving stock (Eq, Show)

-- | The JSON value a Haskell value becomes, with no text written.
dumpd :: Dumpable a => a -> Value
dumpd = dumpValue

-- | Write a Haskell value as JSON text with the given options.
--
-- Compact output is one line with no spaces. Pretty output puts every element
-- of an array or object on its own line, indented by 'dumpsIndent' spaces per
-- level, and ends an object or array with a line holding only the closing
-- bracket. The writer of a plain 'Value' cannot fail, so the result is always
-- 'Right'.
dumps :: Dumpable a => DumpsOptions -> a -> Either DumpError Text
dumps options value =
  Right $
    if dumpsPretty options
      then renderValue (max 0 (dumpsIndent options)) (dumpsSortKeys options) 0 (dumpd value)
      else encodeCompact (dumpd value)

-- | Render a JSON value with one indentation level of @indent@ spaces,
-- optionally sorting object keys.
renderValue :: Int -> Bool -> Int -> Value -> Text
renderValue indent sortKeys level value =
  case value of
    Object objectValue ->
      let pairs =
            if sortKeys
              then sortOn fst (KeyMap.toList objectValue)
              else KeyMap.toList objectValue
       in if null pairs
            then "{}"
            else
              "{\n"
                <> Text.intercalate
                  ",\n"
                  [ spaces (level + indent)
                      <> encodeCompact (String (Key.toText key))
                      <> ": "
                      <> renderValue indent sortKeys (level + indent) child
                  | (key, child) <- pairs
                  ]
                <> "\n"
                <> spaces level
                <> "}"
    Array arrayValue ->
      let values = toList arrayValue
       in if null values
            then "[]"
            else
              "[\n"
                <> Text.intercalate
                  ",\n"
                  [ spaces (level + indent)
                      <> renderValue indent sortKeys (level + indent) child
                  | child <- values
                  ]
                <> "\n"
                <> spaces level
                <> "]"
    _ -> encodeCompact value

-- | Encode a JSON value on one line.
encodeCompact :: Value -> Text
encodeCompact =
  Text.Encoding.decodeUtf8 . LazyByteString.toStrict . Aeson.encode

-- | A run of @count@ spaces.
spaces :: Int -> Text
spaces count = Text.replicate count " "
