-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The passthrough runnable and its assignment and picking variants, following
-- @RunnablePassthrough@, @RunnableAssign@ and @RunnablePick@ of
-- @runnables/passthrough.py@.
--
-- 'runnablePassthrough' returns its input; 'passthroughTap' calls a side
-- function once with the input and then returns it; 'runnableAssign' runs a
-- parallel map on a map input and merges its output into the input, the new
-- keys winning; 'pickRunnable' picks one or several keys of a map input. Each
-- call opens one chain run. t'RunnablePick' is also the serializable identity
-- of a pick: the writer records the picked keys and the reader builds the
-- value back.
module LangChain.Core.Runnables.Passthrough
  ( runnablePassthrough
  , passthroughTap
  , runnableAssign
  , RunnablePick (..)
  , runnablePick
  , pickRunnable
  ) where

import Control.Exception (throwIO)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Config (RunnableConfig)
import LangChain.Core.Load.Serializable
  ( LCField (..)
  , LCSerializable (..)
  , LCValue (..)
  , LoadError (..)
  , Loaded (..)
  , objectFields
  )
import LangChain.Core.Runnables.Base
  ( childConfig
  , mkRunnable
  , runnableParallel
  , withChainRun
  )
import LangChain.Core.Runnables.Types
  ( Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  )

-- | The runnable that returns its input unchanged, named
-- @RunnablePassthrough@.
runnablePassthrough :: ValueRunnable
runnablePassthrough = passthroughTap (\_ _ -> pure ())

-- | A passthrough that calls a side function once with the input and the
-- configuration of a child of its run, then returns the input unchanged.
passthroughTap :: (Value -> RunnableConfig -> IO ()) -> ValueRunnable
passthroughTap tap = mkRunnable name call
  where
    name = "RunnablePassthrough"
    call input config =
      withChainRun config name input id $ \run -> do
        tap input (childConfig run Nothing config)
        pure input

-- | Run a parallel map on a map input and merge its output into the input,
-- the keys of the map output winning over the keys of the input.
--
-- The runnable is named @RunnableAssign\<k1,k2,...\>@; the parallel map runs
-- with the configuration of a child of its run. An input that is not a map
-- fails with 'NotAMap'.
runnableAssign :: [(Text, ValueRunnable)] -> ValueRunnable
runnableAssign entries = mkRunnable name call
  where
    name = "RunnableAssign<" <> Text.intercalate "," (map fst entries) <> ">"
    mapper = runnableParallel entries
    call input config =
      withChainRun config name input id $ \run -> case input of
        Object fields -> do
          output <- runnableInvoke mapper input (childConfig run Nothing config)
          case output of
            Object assigned -> pure (Object (KeyMap.union assigned fields))
            _ -> pure (Object fields)
        _ -> throwIO NotAMap

-- | The keys a pick selects, in the order the caller declared them.
--
-- A single key picks the value of that key; several keys pick the subset of
-- the input that holds them, following the Python @RunnablePick@.
newtype RunnablePick = RunnablePick
  { -- | The keys the runnable picks, in order.
    runnablePickKeys :: [Text]
  }
  deriving stock (Eq, Show)

-- | Build a pick from the keys it selects.
runnablePick :: [Text] -> RunnablePick
runnablePick = RunnablePick

-- | The runnable of a pick, named @RunnablePick\<k1,k2,...\>@.
--
-- A single key returns the value of that key, or 'Null' when it is absent.
-- Several keys return the map of the keys that are present, or 'Null' when
-- none is. An input that is not a map fails with 'NotAMap'.
pickRunnable :: RunnablePick -> ValueRunnable
pickRunnable (RunnablePick keys) = mkRunnable name call
  where
    name = "RunnablePick<" <> Text.intercalate "," keys <> ">"
    call input config =
      withChainRun config name input id $ \_ -> case input of
        Object fields -> pure (pick fields)
        _ -> throwIO NotAMap
    pick fields = case keys of
      [key] -> maybe Null id (KeyMap.lookup (Key.fromText key) fields)
      _ ->
        let picked =
              [ (Key.fromText key, value)
              | key <- keys
              , Just value <- [KeyMap.lookup (Key.fromText key) fields]
              ]
         in if null picked then Null else Object (KeyMap.fromList picked)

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
