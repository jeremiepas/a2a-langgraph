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
  , newStreamMuxFromTransformers
  , muxMakeChild
  , muxSetPump
  , muxPump
  , muxIsRoot
  , muxLog
  , muxScope
  , muxTransformers
  , muxProjections
  , muxOwnerOf
  , muxPush
  , muxForward
  , muxRequestedModes
  , muxClose
  , muxFail
  ) where

import Control.Concurrent.STM (STM, atomically)
import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (foldM, forM, join, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub, partition)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import Data.Typeable (Typeable, cast)
import LangGraph.Stream.Channel
  ( StreamChannel
  , channelClose
  , channelFail
  , channelName
  , channelPush
  , channelSetStampSource
  , newChannel
  , newStampCounter
  )
import Data.Time.Clock.POSIX (getPOSIXTime)
import LangGraph.Stream.Types (EventData (..), EventMethod (..), Namespace (..), ProtocolEvent (..))
import LangGraph.Types (StreamMode, Value)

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
  | -- | A child multiplexer was requested from a mux built from pre-built
    -- transformer values: the transformer factories are missing.
    ChildMuxNeedsFactories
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
  , muxFactories :: Maybe [TransformerFactory StreamMux]
  -- ^ The factories the mux was built from, or 'Nothing' when it was built from
  -- pre-built transformer values.
  , muxPumpRef :: IORef (IO Bool)
  -- ^ The pump that advances the graph by one part, shared with child muxes.
  }

-- | Set the pump of the mux: the action that advances the graph by one part and
-- says whether it made progress. A child mux made afterwards shares it.
muxSetPump :: StreamMux -> IO Bool -> IO ()
muxSetPump mux = writeIORef (muxPumpRef mux)

-- | Advance the graph by one part through the pump of the mux (inherited by a
-- child). Without a pump set, nothing advances and the result is 'False'.
muxPump :: StreamMux -> IO Bool
muxPump mux = join (readIORef (muxPumpRef mux))

-- | Make the child multiplexer of a deeper scope: it builds fresh transformer
-- instances from the same factories at that scope, binds them to the child,
-- shares the pump of this mux and never assigns a sequence number. Fails with
-- 'ChildMuxNeedsFactories' when this mux was built from pre-built transformer
-- values, since those cannot be instantiated again.
muxMakeChild :: StreamMux -> Namespace -> IO StreamMux
muxMakeChild mux scope = case muxFactories mux of
  Nothing -> throwIO ChildMuxNeedsFactories
  Just factories -> do
    child <- buildWith False scope factories (muxPumpRef mux)
    mapM_ (`stBind` child) (muxTransformers child)
    pure child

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

-- | Build a root multiplexer from pre-built transformer values rather than
-- factories. It behaves like 'newStreamMux', but it cannot make a child: its
-- 'muxMakeChild' fails with 'ChildMuxNeedsFactories'.
newStreamMuxFromTransformers :: Namespace -> [StreamTransformer StreamMux] -> IO StreamMux
newStreamMuxFromTransformers scope trs = do
  pumpRef <- newIORef (pure False)
  assembleMux True scope Nothing pumpRef trs

buildMux :: Bool -> Namespace -> [TransformerFactory StreamMux] -> IO StreamMux
buildMux isRoot scope factories = do
  pumpRef <- newIORef (pure False)
  buildWith isRoot scope factories pumpRef

buildWith :: Bool -> Namespace -> [TransformerFactory StreamMux] -> IORef (IO Bool) -> IO StreamMux
buildWith isRoot scope factories pumpRef = do
  built <- forM factories ($ scope)
  assembleMux isRoot scope (Just factories) pumpRef built

assembleMux
  :: Bool
  -> Namespace
  -> Maybe [TransformerFactory StreamMux]
  -> IORef (IO Bool)
  -> [StreamTransformer StreamMux]
  -> IO StreamMux
assembleMux isRoot scope factories pumpRef supplied = do
  let built = orderByLane supplied
  stamps <- newStampCounter
  (projections, owners) <- foldM (register stamps) (Map.empty, Map.empty) built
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
      , muxFactories = factories
      , muxPumpRef = pumpRef
      }
  where
    register stamps (projections, owners) tr = do
      contributed <- stInit tr
      foldM (add stamps tr) (projections, owners) (Map.toList contributed)
    add stamps tr (projections, owners) (key, projection) =
      case Map.lookup key owners of
        Just first -> throwIO (DuplicateProjection key (stName first) (stName tr))
        Nothing -> do
          -- Every push on a projection channel takes a stamp from the one
          -- counter of this mux, so stamps order pushes across channels.
          case projection of
            Projection ch -> channelSetStampSource ch stamps
          pure (Map.insert key projection projections, Map.insert key tr owners)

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
  when kept (appendLog mux ev)
  pure kept
  where
    step kept tr = do
      accepted <- stProcess tr ev
      pure (kept && accepted)

-- | Append an event to the main log, numbering it first when this is the root.
appendLog :: StreamMux -> ProtocolEvent -> IO ()
appendLog mux ev = do
  numbered <-
    if muxIsRoot mux
      then (\n -> ev {eventSeq = Just n}) <$> atomically (muxNextSeq mux)
      else pure ev
  channelPush (muxLog mux) numbered

-- | Forward a push on the named channel @key@ to the main log as an event at
-- the scope of the mux. The method is the channel name when the owning
-- transformer declares its projection native and @custom:<name>@ otherwise
-- (also when no transformer owns the key). The event bypasses the transformer
-- pipeline, so no transformer, the owner included, sees it; the root mux
-- numbers it.
muxForward :: StreamMux -> Text -> Value -> IO ()
muxForward mux key payload = do
  now <- getPOSIXTime
  let native = maybe False stNative (muxOwnerOf mux key)
      method = if native then key else "custom:" <> key
  appendLog
    mux
    ProtocolEvent
      { eventSeq = Nothing
      , eventMethod = EventMethod method
      , eventNamespace = namespaceSegments (muxScope mux)
      , eventTimestamp = floor (now * 1000)
      , eventData = EventRaw payload
      , eventInterrupts = []
      }

-- | The stream modes to request from the graph: the union of the modes declared
-- by the registered transformers, in registration order and without repeats. A
-- mode whose transformer is not registered is not requested.
muxRequestedModes :: StreamMux -> [StreamMode]
muxRequestedModes = nub . concatMap stModes . muxTransformers

-- | End the run normally. Every transformer is finalized in registration order,
-- then every projection channel and the main log are closed, and only then is
-- the first finalizer error re-raised, so a failing finalizer never stops the
-- cleanup of the others.
muxClose :: StreamMux -> IO ()
muxClose mux = do
  errors <- forM (muxTransformers mux) $ \tr -> either Just (const Nothing) <$> try' (stFinalize tr)
  mapM_ closeProjection (Map.elems (muxProjections mux))
  channelClose (muxLog mux)
  case [e | Just e <- errors] of
    e : _ -> throwIO e
    [] -> pure ()
  where
    closeProjection (Projection ch) = channelClose ch

-- | End the run with an error. Every transformer's fail hook is called in
-- registration order, and a hook that raises does not stop the others; then
-- every projection channel and the main log are failed with the error.
muxFail :: StreamMux -> SomeException -> IO ()
muxFail mux err = do
  mapM_ (\tr -> try' (stFail tr err)) (muxTransformers mux)
  mapM_ failProjection (Map.elems (muxProjections mux))
  channelFail (muxLog mux) err
  where
    failProjection (Projection ch) = channelFail ch err

try' :: IO a -> IO (Either SomeException a)
try' = try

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
