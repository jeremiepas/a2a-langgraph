-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The router runnable, which selects a runnable by the key of its input.
--
-- Holds 'routerRunnable', which takes a map of runnables and routes an input of
-- the form @{"key": k, "input": x}@ to the runnable registered under @k@, which
-- receives @x@.
module LangChain.Core.Runnables.Router
  ( routerRunnable
  ) where

import Control.Exception (throwIO)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import LangChain.Core.Runnables.Base
  ( BatchMode (..)
  , Runnable (..)
  , ValueRunnable
  , defaultBatch
  , firstBatchFailure
  , invoke
  )
import LangChain.Core.Runnables.Config (Error (..), configsForBatch)

-- | Build a router from a map of runnables.
--
-- An invoke reads the @key@ and the @input@ of the input map and invokes the
-- runnable registered under the key on the input; an unknown key fails with
-- @No runnable associated with key '<key>'@. A batch routes each element to its
-- own runnable, refuses the whole batch with that failure before invoking any
-- runnable when one key is unknown, and honours 'ReturnErrors' for the failures
-- of the routed runnables.
routerRunnable :: [(Text, ValueRunnable)] -> ValueRunnable
routerRunnable runnables = routed
  where
    routed =
      Runnable
        { run = Nothing
        , step = \input config -> routeOne input >>= \(r, x) -> invoke r config x
        , stream = Nothing
        , customBatch = Just batchRoutes
        }

    -- | The runnable and the input selected by one routing map.
    routeOne :: Value -> Either Error (ValueRunnable, Value)
    routeOne input = case input of
      Object o -> case KeyMap.lookup (Key.fromText "key") o of
        Just (String k) -> case lookup k runnables of
          Just r -> Right (r, maybe Null id (KeyMap.lookup (Key.fromText "input") o))
          Nothing -> Left (Error ("No runnable associated with key '" <> k <> "'"))
        _ -> Left (Error "The input of a router must hold a string key")
      _ -> Left (Error "The input of a router must be a map")

    -- | Route each element, checking every key before any runnable is invoked.
    batchRoutes config mode inputs = case traverse routeOne inputs of
      Left err -> throwIO err
      Right _ -> do
        results <- defaultBatch routed (configsForBatch config inputs) inputs
        case mode of
          ReturnErrors -> pure results
          RaiseOnError -> case firstBatchFailure results of
            Nothing -> pure results
            Just err -> throwIO err
