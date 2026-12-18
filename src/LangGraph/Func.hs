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
  , FunctionShape (..)
  , EntrypointError (..)
  , checkedEntrypoint
  ) where

import Control.Exception (Exception)
import Control.Monad (void)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Maybe (fromMaybe)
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

-- | The shape of the function given to an entrypoint, as the caller declares
-- it: Haskell has no generator functions or signature reflection, so the
-- checks of the Python @entrypoint.__call__@ run on this description.
data FunctionShape = FunctionShape
  { -- | Whether the function is a generator.
    shapeIsGenerator :: Bool
  , -- | The number of parameters of the function.
    shapeParameterCount :: Int
  }
  deriving stock (Eq, Show)

-- | The reason an entrypoint function is refused.
data EntrypointError
  = -- | The function is a generator.
    EntrypointGeneratorNotSupported
  | -- | The function has no parameter, so it cannot receive an input.
    EntrypointNoParameter
  deriving stock (Eq)

-- | Show the message of an entrypoint error.
instance Show EntrypointError where
  show EntrypointGeneratorNotSupported =
    "Generators are not supported in the functional API."
  show EntrypointNoParameter =
    "Entrypoint function must have at least one parameter."

-- | An entrypoint error can abort a run.
instance Exception EntrypointError

-- | Build the node of an entrypoint after refusing, before any graph is built,
-- a generator function and a function with no parameter.
checkedEntrypoint
  :: FunctionShape
  -> EntrypointOptions
  -> WriteSink
  -> (EntrypointInput -> IO EntrypointResult)
  -> Either EntrypointError Node
checkedEntrypoint shape options sink fn
  | shapeIsGenerator shape = Left EntrypointGeneratorNotSupported
  | shapeParameterCount shape < 1 = Left EntrypointNoParameter
  | otherwise = Right (newEntrypoint options sink fn)

-- | Build the node of an entrypoint. The node reads the 'startNode' channel (its
-- input) and the 'previousChannel' channel, and is triggered by 'startNode'
-- only. The result of the function is written to 'endNode' (the value returned)
-- and to 'previousChannel' (the value saved), through the given sink.
--
-- This builder does not run the generator and no-parameter checks of the
-- Python @entrypoint@; use 'checkedEntrypoint' to refuse those functions first.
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
            { entrypointInput = fromMaybe Aeson.Null (field startNode)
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
