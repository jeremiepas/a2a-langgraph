-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The serializable runnable that picks keys from a dictionary input.
--
-- This module ports the serialization identity of @RunnablePick@ from
-- @libs/core/langchain_core/runnables/passthrough.py@ of @langchain-core@
-- 1.8.6. The writer records the picked keys and the reader builds the value
-- back from them.
module LangChain.Core.Runnables.Passthrough
  ( RunnablePick (..)
  -- ^ A runnable that picks keys from a dictionary input.
  , runnablePick
  -- ^ Build a runnable pick from the keys it selects.
  ) where

import Data.Aeson (Value (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCValue (..)
  , LCSerializable (..)
  , LoadError (..)
  , Loaded (..)
  , objectFields
  )

-- | A runnable that picks keys from a dictionary input.
--
-- The keys are kept in the order the caller declared them. A single key picks
-- the value of that key; several keys pick the subset of the input that holds
-- them, following the Python @RunnablePick@.
newtype RunnablePick = RunnablePick
  { -- | The keys the runnable picks, in order.
    runnablePickKeys :: [Text]
  }
  deriving stock (Eq, Show)

-- | Build a runnable pick from the keys it selects.
runnablePick :: [Text] -> RunnablePick
runnablePick = RunnablePick

-- | The LangChain identifier and constructor arguments of a runnable pick.
--
-- The identifier is the current @passthrough@ module path, so an identifier
-- written by the JavaScript package or by the old schema is translated to it
-- before this decoder is called. The @keys@ argument is required and is always
-- written as a JSON array.
instance LCSerializable RunnablePick where
  lcId _ = ["langchain_core", "runnables", "passthrough", "RunnablePick"]
  lcIsSerializable _ = True
  lcToKwargs pick =
    objectFields
      [ LCField
          { lcFieldName = "keys"
          , lcFieldRequired = True
          , lcFieldDefault = Nothing
          , lcFieldValue = LCList (map (LCPlain . String) (runnablePickKeys pick))
          }
      ]
  lcFromKwargs kwargs = case Map.lookup "keys" kwargs of
    Just (LoadedArray values) -> RunnablePick <$> traverse textOf values
    _ -> Left (LCInvalidShape "keys")
    where
      textOf = \case
        LoadedString key -> Right key
        _ -> Left (LCInvalidShape "keys")
