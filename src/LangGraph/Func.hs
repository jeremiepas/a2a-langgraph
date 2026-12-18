-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The functional API: tasks and entrypoints.
module LangGraph.Func
  ( EntrypointOptions (..)
  , EntrypointInput (..)
  , EntrypointResult (..)
  , entrypointOptions
  , previousChannel
  , newEntrypoint
  ) where

import Control.Monad (void)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import LangGraph.Graph.Branch (endNode, startNode)
import LangGraph.Pregel.Node
  ( Node (..)
  , NodeChannels (..)
  , NodeResult (..)
  , mkNode
  )
import LangGraph.Pregel.Write
  ( WriteItem (..)
  , WriteSink
  , WriteEntry (..)
  , WriteSpec (..)
  , WriteValue (..)
  , doWrite
  , writeEntry
  )
import LangGraph.Types (CachePolicy, RetryPolicy, RunConfig, TimeoutPolicy, Value)

-- | The channel that holds the value saved by the previous invocation of the
-- same thread (the Python @PREVIOUS@).
previousChannel :: Text
previousChannel = "__previous__"

-- | The options of an entrypoint: its name, retry policies, cache policy and
-- timeout policy.
data EntrypointOptions = EntrypointOptions
  { -- | The name of the entrypoint node.
    entrypointName :: Text
  , -- | The retry policies of the entrypoint, tried in order.
    entrypointRetryPolicies :: [RetryPolicy]
  , -- | The cache policy of the entrypoint, if any.
    entrypointCachePolicy :: Maybe CachePolicy
  , -- | The timeout policy applied to each attempt of the entrypoint, if any.
    entrypointTimeout :: Maybe TimeoutPolicy
  }

-- | Entrypoint options with the given name and no retry policy, cache policy or
-- timeout.
entrypointOptions :: Text -> EntrypointOptions
entrypointOptions name =
  EntrypointOptions
    { entrypointName = name
    , entrypointRetryPolicies = []
    , entrypointCachePolicy = Nothing
    , entrypointTimeout = Nothing
    }

-- | What the entrypoint function receives: its input, the value saved by the
-- previous invocation of the same thread, and the run configuration.
data EntrypointInput = EntrypointInput
  { -- | The input of the invocation.
    entrypointInput :: Value
  , -- | The previous saved value; absent on the first invocation and, without a
    --   checkpointer, on every invocation.
    entrypointPrevious :: Maybe Value
  , -- | The run configuration.
    entrypointConfig :: RunConfig
  }

-- | What the entrypoint function returns.
data EntrypointResult
  = -- | One value, both returned to the caller and saved for the next invocation.
    EntrypointReturn Value
  | -- | The Python @entrypoint.final@: return @value@ to the caller and save
    --   @save@ as the next @previous@.
    EntrypointFinal
      { -- | The value returned to the caller.
        finalValue :: Value
      , -- | The value saved for the next invocation.
        finalSave :: Value
      }
  deriving stock (Eq, Show)

-- | Build the node of an entrypoint. The node reads the 'startNode' channel (its
-- input) and the 'previousChannel' channel, and is triggered by 'startNode'
-- only. The result of the function is written to 'endNode' (the value returned)
-- and to 'previousChannel' (the value saved), through the given sink.
newEntrypoint :: EntrypointOptions -> WriteSink -> (EntrypointInput -> IO EntrypointResult) -> Node
newEntrypoint options sink fn =
  (mkNode (entrypointName options) (NodeMany [startNode, previousChannel]) [startNode] body)
    { nodeWriters = [\result _ -> void (doWrite sink writes result)]
    , nodeRetryPolicies = entrypointRetryPolicies options
    , nodeCachePolicy = entrypointCachePolicy options
    , nodeTimeout = entrypointTimeout options
    }
  where
    body input config = do
      let field name = case input of
            Aeson.Object o -> KeyMap.lookup (Key.fromText name) o
            _ -> Nothing
          previous = case field previousChannel of
            Just Aeson.Null -> Nothing
            other -> other
      result <-
        fn
          EntrypointInput
            { entrypointInput = maybe Aeson.Null id (field startNode)
            , entrypointPrevious = previous
            , entrypointConfig = config
            }
      let (returned, saved) = case result of
            EntrypointReturn v -> (v, v)
            EntrypointFinal v s -> (v, s)
      pure (NodeUpdate (Aeson.object ["value" Aeson..= returned, "save" Aeson..= saved]))
    writes =
      WriteSpec
        [ WriteSingle ((writeEntry endNode WritePassthrough) {writeMapper = Just (pick "value")})
        , WriteSingle ((writeEntry previousChannel WritePassthrough) {writeMapper = Just (pick "save")})
        ]
    pick name result = case result of
      Aeson.Object o -> KeyMap.lookup (Key.fromText name) o
      _ -> Nothing
