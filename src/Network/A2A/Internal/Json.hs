-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | Helpers for the JSON encoding of the Agent2Agent (A2A) protocol. An absent field has the
-- default value of its type, as in ProtoJSON: a sender may leave out an empty text, an empty list
-- or a false flag.
module Network.A2A.Internal.Json
  ( -- * Encoding
    objectOf
  , (.=!)
  , (.=?)
  , (.=*)
  , flagField

    -- * Decoding
  , textField
  , optTextField
  , listField
  , boolField
  ) where

import Data.Aeson (FromJSON, Key, Object, ToJSON, Value, object, (.!=), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T

-- | An object made of the fields that are there.
objectOf :: [Maybe Pair] -> Value
objectOf = object . catMaybes

-- | A field that is always written.
(.=!) :: (ToJSON a) => Key -> a -> Maybe Pair
key .=! value = Just (key .= value)

-- | A field that is written when it has a value.
(.=?) :: (ToJSON a) => Key -> Maybe a -> Maybe Pair
key .=? value = (key .=) <$> value

-- | A list that is written when it is not empty.
(.=*) :: (ToJSON a) => Key -> [a] -> Maybe Pair
key .=* values
  | null values = Nothing
  | otherwise = Just (key .= values)

-- | A flag that is written when it is set.
flagField :: Key -> Bool -> Maybe Pair
flagField key flag
  | flag = Just (key .= True)
  | otherwise = Nothing

infixr 8 .=!, .=?, .=*

-- | A text: empty when the field is absent or null.
textField :: Object -> Key -> Parser Text
textField o key = o .:? key .!= ""

-- | A text that may be missing: an absent, null or empty field is 'Nothing'.
optTextField :: Object -> Key -> Parser (Maybe Text)
optTextField o key = do
  found <- o .:? key
  pure (found >>= \text -> if T.null text then Nothing else Just text)

-- | A list: empty when the field is absent or null.
listField :: (FromJSON a) => Object -> Key -> Parser [a]
listField o key = o .:? key .!= []

-- | A flag: false when the field is absent or null.
boolField :: Object -> Key -> Parser Bool
boolField o key = o .:? key .!= False
