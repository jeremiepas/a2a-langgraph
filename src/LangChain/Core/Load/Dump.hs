-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE UndecidableInstances #-}

-- | The writer: a serializable value or plain JSON data to a JSON value and to
-- JSON text, with field selection, secret markers and dictionary escaping.
module LangChain.Core.Load.Dump
  ( Dumpable (..)
  , DumpsOptions (..)
  , defaultDumpsOptions
  , DumpError (..)
  , dumpd
  , dumps
  ) where

import Data.Aeson (Value (..), encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as ByteStringLazy
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Load.Serializable
  ( LCSerializable
  , serializedToValue
  , toSerialized
  )
import LangChain.Core.Load.Validation (escapeValue)

-- | A value the writer can turn into JSON.
--
-- A value that is not JSON data and does not opt into serialization is written
-- by its 'LangChain.Core.Load.Serializable.LCSerializable' declaration as the
-- @not_implemented@ form rather than by a caller's fallback.
class Dumpable a where
  -- | Write a value as the JSON it contributes to its container.
  dumpValue :: a -> Value

-- | Any serializable value writes its LangChain envelope.
instance {-# OVERLAPPABLE #-} LCSerializable a => Dumpable a where
  dumpValue = serializedToValue . toSerialized

-- | A JSON value is already JSON. Its plain dictionaries are escaped so that
-- user data which looks like a LangChain object is never confused with one.
instance Dumpable Value where
  dumpValue = escapeValue

-- | A list writes a JSON array of its elements.
instance Dumpable a => Dumpable [a] where
  dumpValue = toJSON . map dumpValue

-- | A map writes a JSON object whose values are each written in turn.
instance Dumpable a => Dumpable (Map Text a) where
  dumpValue =
    Object
      . KeyMap.fromList
      . map (\(key, value) -> (Key.fromText key, dumpValue value))
      . Map.toList

-- | A JSON number from an 'Int'.
instance Dumpable Int where
  dumpValue = toJSON

-- | A JSON number from an 'Integer'.
instance Dumpable Integer where
  dumpValue = toJSON

-- | A JSON number from a 'Double'.
instance Dumpable Double where
  dumpValue = toJSON

-- | A JSON boolean.
instance Dumpable Bool where
  dumpValue = toJSON

-- | A JSON string.
instance Dumpable Text where
  dumpValue = toJSON

-- | The unit value is written as JSON null.
instance Dumpable () where
  dumpValue _ = Null

-- | An optional value is written as null when absent and as its content
-- otherwise.
instance Dumpable a => Dumpable (Maybe a) where
  dumpValue Nothing = Null
  dumpValue (Just value) = dumpValue value

-- | The formatting choices of the text writer.
data DumpsOptions = DumpsOptions
  { -- | Whether to pretty print the JSON text.
    dumpsPretty :: !Bool
  , -- | The number of spaces per nesting level when pretty printing.
    dumpsIndent :: !Int
  , -- | Whether to sort object keys in the written text.
    dumpsSortKeys :: !Bool
  }
  deriving stock (Eq, Show)

-- | The default text options: compact output, and an indent of two spaces when
-- pretty printing is enabled.
defaultDumpsOptions :: DumpsOptions
defaultDumpsOptions =
  DumpsOptions
    { dumpsPretty = False
    , dumpsIndent = 2
    , dumpsSortKeys = False
    }

-- | The reasons the text writer can refuse a value.
data DumpError
  = -- | The value could not be encoded as JSON text.
    DumpNotJson !Text
  deriving stock (Eq, Show)

-- | Write a value as JSON.
dumpd :: Dumpable a => a -> Value
dumpd = dumpValue

-- | Write a value as JSON text with the given formatting choices.
--
-- The writer has no caller-supplied default encoder: a value that is neither
-- JSON nor serializable takes the @not_implemented@ form of its type instead
-- of a caller's fallback.
dumps :: Dumpable a => DumpsOptions -> a -> Either DumpError Text
dumps options value = Right (renderValue options (dumpd value))

-- | Render a JSON value with the given formatting choices.
renderValue :: DumpsOptions -> Value -> Text
renderValue options value
  | dumpsPretty options = renderPretty options (max 0 (dumpsIndent options)) 0 value
  | otherwise = renderCompact options value

-- | Render a JSON value on one line.
renderCompact :: DumpsOptions -> Value -> Text
renderCompact options = \case
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  Number number -> jsonText (Number number)
  String text -> jsonText (String text)
  Array values ->
    "["
      <> Text.intercalate "," (map (renderCompact options) (toList values))
      <> "]"
  Object pairs ->
    "{"
      <> Text.intercalate
           ","
           [ jsonText (String (Key.toText key))
               <> ":"
               <> renderCompact options value
           | (key, value) <- orderedPairs options pairs
           ]
      <> "}"

-- | Render a JSON value with one element per line and the configured indent.
renderPretty :: DumpsOptions -> Int -> Int -> Value -> Text
renderPretty options indent level = \case
  Array values
    | null elements -> "[]"
    | otherwise ->
        "[\n"
          <> Text.intercalate
               ",\n"
               [ padding indent (level + 1)
                   <> renderPretty options indent (level + 1) value
               | value <- elements
               ]
          <> "\n"
          <> padding indent level
          <> "]"
    where
      elements = toList values
  Object pairs
    | null fields -> "{}"
    | otherwise ->
        "{\n"
          <> Text.intercalate
               ",\n"
               [ padding indent (level + 1)
                   <> jsonText (String (Key.toText key))
                   <> ": "
                   <> renderPretty options indent (level + 1) value
               | (key, value) <- fields
               ]
          <> "\n"
          <> padding indent level
          <> "}"
    where
      fields = orderedPairs options pairs
  scalar -> renderCompact options scalar

-- | The object fields in the order the writer emits them.
orderedPairs :: DumpsOptions -> KeyMap.KeyMap Value -> [(Key.Key, Value)]
orderedPairs options pairs
  | dumpsSortKeys options = sortOn (Key.toText . fst) (KeyMap.toList pairs)
  | otherwise = KeyMap.toList pairs

-- | The compact JSON text of one complete JSON value, used for scalars.
jsonText :: Value -> Text
jsonText = TextEncoding.decodeUtf8 . ByteStringLazy.toStrict . encode

-- | The indentation of one nesting level.
padding :: Int -> Int -> Text
padding indent level = Text.replicate (indent * level) " "
