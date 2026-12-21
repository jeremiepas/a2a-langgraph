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
-- | The stream multiplexer and its transformer pipeline.
module LangGraph.Stream.Mux
  ( Projection (..)
  , projectionName
  , projectionChannel
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  ) where

import Control.Exception (SomeException)
import Data.Map (Map)
import Data.Text (Text)
import Data.Typeable (Typeable, cast)
import LangGraph.Stream.Channel (StreamChannel, channelName)
import LangGraph.Stream.Types (Namespace, ProtocolEvent)
import LangGraph.Types (StreamMode)

-- | One named projection of a transformer: a channel whose item type is hidden
-- behind a 'Typeable' existential, so that channels of different item types can
-- live in one map and be recovered by their type with 'projectionChannel'.
data Projection = forall a. Typeable a => Projection (StreamChannel a)

-- | The name of the channel behind a projection.
projectionName :: Projection -> Text
projectionName (Projection ch) = channelName ch

-- | Recover the channel of a projection at the item type @a@, or 'Nothing' when
-- the projection holds items of another type.
projectionChannel :: Typeable a => Projection -> Maybe (StreamChannel a)
projectionChannel (Projection ch) = cast ch

-- | A transformer of the multiplexer pipeline. The type parameter @mux@ is the
-- owning multiplexer that the transformer receives when it is registered.
data StreamTransformer mux = StreamTransformer
  { stName :: Text
  -- ^ The name of the transformer, used in registration errors.
  , stModes :: [StreamMode]
  -- ^ The stream modes the transformer consumes; the run requests their union.
  , stBeforeBuiltins :: Bool
  -- ^ Whether the transformer belongs to the pre-built lane, registered ahead
  -- of the others.
  , stNative :: Bool
  -- ^ Whether the projection keys are native: readable as direct accessors of
  -- the run, and used as the method of a push on a named channel.
  , stInit :: IO (Map Text Projection)
  -- ^ Supply the initial projection of named channels.
  , stProcess :: ProtocolEvent -> IO Bool
  -- ^ Process one event; the result says whether to keep it in the main log.
  , stFinalize :: IO ()
  -- ^ Called when the run ends normally.
  , stFail :: SomeException -> IO ()
  -- ^ Called with the error when the run fails.
  , stBind :: mux -> IO ()
  -- ^ Receive the owning multiplexer when the transformer is registered.
  }

-- | A function that builds a transformer for the scope of a run, so that a
-- child multiplexer can build its own transformers.
type TransformerFactory mux = Namespace -> IO (StreamTransformer mux)

-- | A transformer with no mode, no projection, an accepting process step and
-- no-op finalizer, fail hook and bind, in the default lane and not native.
baseTransformer :: Text -> StreamTransformer mux
baseTransformer name =
  StreamTransformer
    { stName = name
    , stModes = []
    , stBeforeBuiltins = False
    , stNative = False
    , stInit = pure mempty
    , stProcess = \_ -> pure True
    , stFinalize = pure ()
    , stFail = \_ -> pure ()
    , stBind = \_ -> pure ()
    }
