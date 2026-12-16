-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The key of a cache entry.
module LangGraph.Cache.Key (freezeValue) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (sortOn)
import qualified Data.Vector as Vector
import LangGraph.Types (Value)

-- | The nesting depth after which 'freezeValue' stops walking a value.
freezeDepth :: Int
freezeDepth = 10

-- | Freeze a value into its canonical form, following @_freeze@ of the Python
-- source.
--
-- An object becomes an array of @[key, value]@ pairs sorted by key, so the
-- insertion order of the keys does not matter; an array keeps its order; a
-- scalar is returned unchanged. The walk stops after a nesting depth of @10@:
-- a value nested deeper is kept as it is.
freezeValue :: Value -> Value
freezeValue = go freezeDepth
  where
    go :: Int -> Value -> Value
    go depth value
      | depth <= 0 = value
      | otherwise =
          case value of
            Aeson.Object object ->
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.Array (Vector.fromList [Aeson.String (Key.toText key), go (depth - 1) item])
                    | (key, item) <- sortOn fst (KeyMap.toList object)
                    ]
                )
            Aeson.Array items -> Aeson.Array (Vector.map (go (depth - 1)) items)
            _ -> value
