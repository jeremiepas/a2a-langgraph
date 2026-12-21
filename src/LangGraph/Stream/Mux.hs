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
  , StreamError (..)
  , StreamMux
  , newStreamMux
  , newChildStreamMux
  , muxIsRoot
  , muxLog
  , muxScope
  , muxTransformers
  , muxProjections
  , muxOwnerOf
  , muxPush
  ) where

import Control.Concurrent.STM (STM, atomically)
import Control.Exception (Exception, SomeException, throwIO)
import Control.Monad (foldM, forM, when)
import Data.List (partition)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import Data.Typeable (Typeable, cast)
import LangGraph.Stream.Channel (StreamChannel, channelName, channelPush, newChannel, newStampCounter)
import LangGraph.Stream.Types (Namespace, ProtocolEvent (..))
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

-- | A misuse of the multiplexer.
data StreamError
  = -- | Two transformers contribute the same projection key: the key, then the
    -- names of the first and of the second owner.
    DuplicateProjection Text Text Text
  deriving stock (Eq, Show)

instance Exception StreamError

-- | The multiplexer: the scope of the run, the registered transformers in
-- registration order and the merged projections with the owner of each key.
data StreamMux = StreamMux
  { muxScope :: Namespace
  -- ^ The namespace of the run the multiplexer serves.
  , muxTransformers :: [StreamTransformer StreamMux]
  -- ^ The registered transformers, in registration order.
  , muxProjections :: Map Text Projection
  -- ^ The projections of every transformer, by key.
  , muxOwners :: Map Text (StreamTransformer StreamMux)
  -- ^ The transformer that contributed each projection key.
  , muxIsRoot :: Bool
  -- ^ Whether this is the root multiplexer, the only one that numbers events.
  , muxLog :: StreamChannel ProtocolEvent
  -- ^ The main event log, appended to by 'muxPush'.
  , muxNextSeq :: STM Int
  -- ^ The root sequence counter, starting at 1; unused by a child mux.
  }

-- | The transformer that contributed a projection key, if any.
muxOwnerOf :: StreamMux -> Text -> Maybe (StreamTransformer StreamMux)
muxOwnerOf mux key = Map.lookup key (muxOwners mux)

-- | Order transformers by lane: those flagged 'stBeforeBuiltins' come first,
-- the others follow, and the supplied order is kept inside each lane.
orderByLane :: [StreamTransformer mux] -> [StreamTransformer mux]
orderByLane trs = pre <> rest
  where
    (pre, rest) = partition stBeforeBuiltins trs

-- | Build the multiplexer of a scope: build every factory in the supplied
-- order, place the transformers flagged 'stBeforeBuiltins' ahead of the others
-- (keeping the supplied order in each lane), merge the projections and record
-- each transformer by key. Fails with 'DuplicateProjection' naming the key and
-- both owners when two transformers contribute the same key.
--
-- The result is a root multiplexer: it numbers the events it appends.
newStreamMux :: Namespace -> [TransformerFactory StreamMux] -> IO StreamMux
newStreamMux = buildMux True

-- | Build a child multiplexer of a scope, like 'newStreamMux' but not a root:
-- it never assigns a sequence number, so an event forwarded into it keeps the
-- number the root gave it.
newChildStreamMux :: Namespace -> [TransformerFactory StreamMux] -> IO StreamMux
newChildStreamMux = buildMux False

buildMux :: Bool -> Namespace -> [TransformerFactory StreamMux] -> IO StreamMux
buildMux isRoot scope factories = do
  built <- orderByLane <$> forM factories ($ scope)
  (projections, owners) <- foldM register (Map.empty, Map.empty) built
  logChannel <- newChannel "events"
  nextSeq <- newStampCounter
  pure
    StreamMux
      { muxScope = scope
      , muxTransformers = built
      , muxProjections = projections
      , muxOwners = owners
      , muxIsRoot = isRoot
      , muxLog = logChannel
      , muxNextSeq = nextSeq
      }
  where
    register (projections, owners) tr = do
      contributed <- stInit tr
      foldM (add tr) (projections, owners) (Map.toList contributed)
    add tr (projections, owners) (key, projection) =
      case Map.lookup key owners of
        Just first -> throwIO (DuplicateProjection key (stName first) (stName tr))
        Nothing -> pure (Map.insert key projection projections, Map.insert key tr owners)

-- | Route one event through every transformer in registration order. Every
-- transformer sees the event, whatever a preceding one returned, so the side
-- effects already produced are kept. The result says whether the event stays in
-- the main log: 'False' as soon as one transformer rejected it.
--
-- A kept event is appended to the main log. The root multiplexer assigns the
-- sequence number immediately before that append, after every transformer has
-- run, so an event forwarded during 'stProcess' is numbered before the event
-- that caused it. A child multiplexer never assigns one: the event keeps the
-- number it already has.
muxPush :: StreamMux -> ProtocolEvent -> IO Bool
muxPush mux ev = do
  kept <- foldM step True (muxTransformers mux)
  when kept $ do
    numbered <-
      if muxIsRoot mux
        then (\n -> ev {eventSeq = Just n}) <$> atomically (muxNextSeq mux)
        else pure ev
    channelPush (muxLog mux) numbered
  pure kept
  where
    step kept tr = do
      accepted <- stProcess tr ev
      pure (kept && accepted)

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
