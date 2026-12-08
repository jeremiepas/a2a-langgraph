-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangChain <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The allowlisted reader: a JSON value back into a typed Haskell value, with
-- the registry, the mapping table, the depth limit and the validator.
module LangChain.Core.Load.Load
  ( loadData
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import LangChain.Core.Load.Serializable (Loaded (..))
import LangChain.Core.Load.Validation (unescapeValue)

-- | Read a JSON value as plain data, unwrapping the escaped user dictionaries
-- the writer produced.
--
-- The escape rule is applied before any object is considered for construction,
-- so the contents of an escaped dictionary are returned as data and a nested
-- @lc@ key is never treated as a constructor. An ordinary dictionary and a
-- list recurse into their values, so a nested escaped dictionary is unwrapped
-- too. This is the reader's data path: it never consults a registry and never
-- builds a serializable value.
loadData :: Value -> Loaded
loadData = plainToLoaded . unescapeValue

-- | Convert already-unescaped JSON data to 'Loaded' without constructing any
-- serializable object.
plainToLoaded :: Value -> Loaded
plainToLoaded = \case
  Null -> LoadedNull
  Bool value -> LoadedBool value
  Number value -> LoadedNumber value
  String value -> LoadedString value
  Array values -> LoadedArray (map plainToLoaded (toList values))
  Object value ->
    LoadedObject
      ( Map.fromList
          [ (Key.toText key, plainToLoaded nested)
          | (key, nested) <- KeyMap.toList value
          ]
      )
