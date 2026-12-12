-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The passthrough runnable and its assignment and picking variants.
--
-- Holds 'runnablePassthrough', the identity runnable that passes its input
-- through unchanged; 'passthroughTap', which runs a side function once with the
-- input and then returns the input; 'runnableAssign', which merges the output of
-- a parallel map of runnables into a dictionary input; and 'runnablePick', which
-- picks the values of one or more keys from a dictionary input.
-- 'RunnablePick' is the serializable identity of a pick (serialization change):
-- the writer records the picked keys and the reader builds the value back.
module LangChain.Core.Runnables.Passthrough
  ( runnablePassthrough
  , passthroughTap
  , runnableAssign
  , runnablePick
  , RunnablePick (..)
  ) where

import Data.Aeson (Value (..), object)
import qualified Data.Map.Strict as Map
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCValue (..)
  , LCSerializable (..)
  , LoadError (..)
  , Loaded (..)
  , objectFields
  )
import LangChain.Core.Runnables.Base
  (Runnable (..), ValueRunnable, fromFunction, invoke, runnableParallel)
import LangChain.Core.Runnables.Config (Error (..))
import LangChain.Core.Runnables.Utils (addValues)

-- | The runnable that passes its input through unchanged.
--
-- It is the identity on values: the input is returned as the output, so it can
-- be used alongside other runnables of a parallel map to keep one branch of the
-- input while the others transform it.
runnablePassthrough :: ValueRunnable
runnablePassthrough = fromFunction id

-- | A passthrough runnable that runs a side function once with the input.
--
-- The side function is called once with the input, and its result is discarded;
-- the output of the runnable is the input, unchanged. The step of a runnable is
-- pure, so the side function is pure as well: a test that wants to observe the
-- call records the input in an @IORef@ through the closure it passes.
passthroughTap :: (Value -> ()) -> ValueRunnable
passthroughTap tap =
  Runnable
    { run = Nothing
    , step = \input _config -> (tap input) `seq` (Right input)
    , stream = Nothing
    , customBatch = Nothing
    }

-- | A runnable that merges the output of a parallel map into a dictionary input.
--
-- The entries are the value runnables of the parallel map, in the order of the
-- list. On an invoke the input must be a dictionary; otherwise the error
-- "The input to RunnablePassthrough.assign() must be a dict." is raised. When it
-- is a dictionary, the entries are invoked on the input and their gathered
-- output is added to the input with 'addValues', so the output keeps the keys of
-- the input and gains the keys of the map.
runnableAssign :: [(Text, ValueRunnable)] -> ValueRunnable
runnableAssign entries =
  let mapper = runnableParallel entries
  in Runnable
    { run = Nothing
    , step = \input config -> case input of
        Object _ -> case invoke mapper config input of
          Right mapOutput -> addValues input mapOutput
          Left err -> Left err
        _ -> Left (Error "The input to RunnablePassthrough.assign() must be a dict.")
    , stream = Nothing
    , customBatch = Nothing
    }

-- | A runnable that picks the values of one or more keys from a dictionary input.
--
-- A single key picks the value of that key, or 'Null' when the key is absent.
-- Several keys pick the object of the keys that are present in the input, or
-- 'Null' when none of them is present. When the input is not a dictionary the
-- error "The input to RunnablePassthrough.assign() must be a dict." is raised.
runnablePick :: [Text] -> ValueRunnable
runnablePick keys =
  Runnable
    { run = Nothing
    , step = \input _config -> pickStep input
    , stream = Nothing
    , customBatch = Nothing
    }
  where
    -- | Pick the keys of a dictionary input, following the single-key and
    -- multi-key rules of Python's 'RunnablePick'.
    pickStep :: Value -> Either Error Value
    pickStep input = case input of
      Object m -> case keys of
        [] -> Right Null
        [k] ->
          case KeyMap.lookup (Key.fromText k) m of
            Just v -> Right v
            Nothing -> Right Null
        _ ->
          let picked =
                [ (Key.fromText k, v)
                | k <- keys
                , Just v <- [KeyMap.lookup (Key.fromText k) m]
                ]
          in case picked of
            [] -> Right Null
            _ -> Right (object picked)
      _ -> Left (Error "The input to RunnablePassthrough.assign() must be a dict.")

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
