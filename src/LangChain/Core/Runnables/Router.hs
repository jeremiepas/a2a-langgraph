-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The router runnable, which selects a runnable by the key of its input,
-- following @RouterRunnable@ of @runnables/router.py@.
module LangChain.Core.Runnables.Router
  ( routerRunnable
  ) where

import Control.Exception (throwIO)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangChain.Core.Runnables.Base (childConfig, defaultBatch, defaultStream, defaultTransform, withChainRun)
import LangChain.Core.Runnables.Types
  ( Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  )

-- | Build a router named @RouterRunnable@ from its runnables by key.
--
-- An input is a map @{"key": k, "input": x}@: the invoke opens one chain run
-- and invokes the runnable of @k@ on @x@ as a child of that run. An unknown key
-- fails with 'UnknownRouterKey' (@No runnable associated with key '<key>'@),
-- and an input of another shape with 'RouterInputShape'. A batch checks every
-- key before invoking any runnable and fails with 'UnknownRouterKeys' when one
-- is unknown; it then invokes each element under the concurrency limit and
-- honours 'LangChain.Core.Runnables.Types.ReturnErrors'.
routerRunnable :: [(Text, ValueRunnable)] -> ValueRunnable
routerRunnable runnables =
  Runnable
    { runnableName = name
    , runnableInvoke = call
    , runnableBatch = \pairs mode -> do
        case traverse (route . fst) pairs of
          Right _ -> pure ()
          Left UnknownRouterKey {} -> throwIO UnknownRouterKeys
          Left failure -> throwIO failure
        defaultBatch call pairs mode
    , runnableStream = defaultStream call
    , runnableTransform = defaultTransform (defaultStream call)
    }
  where
    name = "RouterRunnable"
    call input config = do
      (runnable, actual) <- either throwIO pure (route input)
      withChainRun config name input id $ \run ->
        runnableInvoke runnable actual (childConfig run Nothing config)
    route = \case
      Object fields -> case KeyMap.lookup "key" fields of
        Just (String key) -> case lookup key runnables of
          Just runnable -> Right (runnable, fromMaybe Null (KeyMap.lookup "input" fields))
          Nothing -> Left (UnknownRouterKey key)
        _ -> Left RouterInputShape
      _ -> Left RouterInputShape
