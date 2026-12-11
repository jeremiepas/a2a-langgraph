-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The tracing context.
--
-- Two blocks replace the context variables of @tracers/context.py@: one turns
-- tracing on for a block and one collects the runs of a block. Each block adds
-- its handler to the configuration it is given and passes the result to the
-- action; the caller's configuration is a value and stays unchanged.
--
-- Python keeps the active handler in a context variable that the block sets and
-- resets. Haskell has no such ambient state, so a block takes a configuration
-- and returns a new one to the action: the handler reaches only the calls made
-- with the configuration the block gives, and a later call made with the
-- caller's configuration cannot reach it. The LangSmith client is not part of
-- the library; the blocks work with any 'Tracer'.
module LangChain.Core.Tracers.Context
  ( withHandler
  , withTracing
  , withRunCollector
  , withRunCollectorFor
  ) where

import Data.UUID (UUID)
import LangChain.Core.Callbacks.Base
  ( CallbackHandler (..)
  , CallbackSpec (..)
  , addHandler
  )
import LangChain.Core.Callbacks.Config (RunnableConfig (..))
import LangChain.Core.Tracers.Base (Tracer, tracerHandler)
import LangChain.Core.Tracers.RunCollector
  ( RunCollector
  , newRunCollector
  , runCollectorTracer
  )

-- | Add a handler to the callbacks of a configuration.
--
-- A call without callbacks gets a one-handler list, a handler list gets the
-- handler appended, and a manager gets an inheritable handler. A handler whose
-- name is already present is not added a second time.
withHandler :: CallbackHandler -> RunnableConfig -> RunnableConfig
withHandler handler config = config {rcCallbacks = callbacks}
  where
    callbacks = case rcCallbacks config of
      NoCallbacks -> HandlerList [handler]
      HandlerList handlers
        | any sameName handlers -> HandlerList handlers
        | otherwise -> HandlerList (handlers <> [handler])
      ManagerCallbacks manager ->
        ManagerCallbacks (addHandler True handler manager)
    sameName other = handlerName other == handlerName handler

-- | Run an action with tracing turned on.
--
-- The action receives the configuration completed with the tracer; a tracer
-- whose name is already present is not added twice.
withTracing :: Tracer -> RunnableConfig -> (RunnableConfig -> IO a) -> IO a
withTracing tracer config action =
  action (withHandler (tracerHandler tracer) config)

-- | Run an action that collects the root runs of the block.
--
-- The collector is built without a reference example identifier.
withRunCollector ::
  RunnableConfig -> (RunnableConfig -> RunCollector -> IO a) -> IO a
withRunCollector = withRunCollectorFor Nothing

-- | Run an action that collects the root runs of the block, setting the given
-- reference example identifier on every collected run.
withRunCollectorFor ::
  Maybe UUID ->
  RunnableConfig ->
  (RunnableConfig -> RunCollector -> IO a) ->
  IO a
withRunCollectorFor exampleId config action = do
  collector <- newRunCollector exampleId
  action (withHandler (tracerHandler (runCollectorTracer collector)) config) collector
