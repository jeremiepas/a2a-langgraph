-- | Temporary debug probes for the listener failures.
-- |
-- | Each probe runs one scenario and appends the full outcome (result, listener
-- counts, recorded events, any escaped exception) to a file in /tmp/opencode so
-- the details can be read even when the CI output is truncated.
module LangChain.Core.Runnables.DebugSpec (spec) where

import Control.Exception (throwIO, toException, try)
import Data.Aeson (Value, object, (.=), toJSON)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import LangChain.Core.Runnables.Base
  ( Runnable (..)
  , ValueRunnable
  , fromFunction
  , invoke
  , runnableSequence
  , sequenceToValue
  , withChainRun
  , RootListeners (..)
  , Run (..)
  , rootListenersTracer
  , withListeners
  )
import LangChain.Core.Runnables.Callbacks
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , RunId (..)
  , RunManager (..)
  , defaultHandlerIgnore
  , defaultStartOptions
  , onChainStart
  , chainEnd
  , chainError
  )
import LangChain.Core.Runnables.Config
  ( Error (..)
  , RunnableConfig (..)
  , configCallbackManager
  , defaultRunnableConfig
  )
import qualified Data.Map.Strict as Map
import System.IO (writeFile)
import Test.Hspec (Spec, describe, it)

-- | A value step that returns its input unchanged.
identityStep :: ValueRunnable
identityStep = fromFunction id :: ValueRunnable

-- | A value step that returns "foo".
chatStep :: ValueRunnable
chatStep = fromFunction (const (String "foo")) :: ValueRunnable

-- | A sequence of the prompt and the chat model, as a value runnable.
promptChatChain :: ValueRunnable
promptChatChain = sequenceToValue (runnableSequence [identityStep, chatStep])

-- | The input of the chain.
chainInput :: Value
chainInput = object [ "question" .= (String "Who are you?") ]

-- | A value runnable adapted to the callback-handler configuration type.
asCallbackHandler :: ValueRunnable -> Runnable Value Value CallbackHandler
asCallbackHandler inner =
  Runnable
    { run = Nothing
    , step = \input config -> invoke inner (unitConfig config) input
    , stream = Nothing
    , customBatch = Nothing
    }
  where
    unitConfig :: RunnableConfig CallbackHandler -> RunnableConfig ()
    unitConfig config = RunnableConfig
      { recursionLimit = recursionLimit config
      , tags = tags config
      , metadata = metadata config
      , callbacks = []
      , concurrencyLimit = concurrencyLimit config
      , runId = runId config
      }

-- | A callback handler that records every event it receives, newest first.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler events =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = True
    , handlerOn = \event -> modifyIORef' events (\acc -> event : acc)
    }

-- | Build the listeners that record the runs they are given into the given refs.
recordingListeners ::
  IORef [Run] ->
  IORef [Run] ->
  IORef [Run] ->
  RootListeners
recordingListeners startRef endRef errorRef =
  RootListeners
    { onStart = \run -> modifyIORef' startRef (\acc -> run : acc)
    , onEnd = \run -> modifyIORef' endRef (\acc -> run : acc)
    , onError = \run -> modifyIORef' errorRef (\acc -> run : acc)
    }

-- | Show one run for diagnostics.
showRun :: Run -> String
showRun run =
  "runId=" ++ show (runIdentifier run)
  ++ " name=" ++ show (runName run)
  ++ " input=" ++ show (runInput run)
  ++ " output=" ++ show (runOutput run)
  ++ " error=" ++ case runError run of
    Nothing -> "Nothing"
    Just failure -> "Just " ++ show failure
  ++ " tags=" ++ show (runTags run)
  ++ " metadata=" ++ show (runMetadata run)

-- | Run one diagnostic scenario and write the outcome to the debug file.
diagnose :: Show a => String -> IO a -> IO ()
diagnose label action = do
  outcome <- try action
  writeFile ("/tmp/opencode/debug-" ++ label ++ ".txt") (label ++ ": " ++ show outcome)

-- | The failing inner runnable.
failing :: ValueRunnable
failing =
  Runnable
    (Nothing :: Maybe (RunnableConfig ()))
    (\_input _config -> Left (Error "boom"))
    Nothing
    Nothing

spec :: Spec
spec = describe "debug probes" $ do
  it "probe 1: withListeners, failing inner, no callbacks" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler failing)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    diagnose "probe1" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 2: withListeners, success, no callbacks" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    diagnose "probe2" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 3: withListeners, success, recording handler in the config" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    events <- newIORef ([] :: [CallbackEvent])
    let handler = recordingHandler events
        listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config = defaultRunnableConfig { callbacks = [handler] } :: RunnableConfig CallbackHandler
    diagnose "probe3" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      recorded <- readIORef events
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents, length recorded
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        , recorded
        )
  it "probe 4: withListeners, failing inner, recording handler in the config" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    events <- newIORef ([] :: [CallbackEvent])
    let handler = recordingHandler events
        listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler failing)
        config = defaultRunnableConfig { callbacks = [handler] } :: RunnableConfig CallbackHandler
    diagnose "probe4" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      recorded <- readIORef events
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents, length recorded
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        , recorded
        )
  it "probe 5: withListeners, success, inside a chain group" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    events <- newIORef ([] :: [CallbackEvent])
    let handler = recordingHandler events
        listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config =
          defaultRunnableConfig { runId = Just "group", callbacks = [handler] }
            :: RunnableConfig CallbackHandler
    diagnose "probe5" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      recorded <- readIORef events
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents, length recorded
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        , recorded
        )
  it "probe 6: tracer handlerOn called directly" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        tracer = rootListenersTracer listeners
        meta =
          EventMeta
            { eventRunId = RunId "test"
            , eventParentRunId = Nothing
            , eventTags = []
            , eventMetadata = Map.empty
            }
    diagnose "probe6" $ do
      startOutcome <-
        try (handlerOn tracer (EvChainStart meta (object [ "name" .= (String "MyRun") ]) chainInput))
      endOutcome <- try (handlerOn tracer (EvChainEnd meta (String "foo")))
      errorOutcome <- try (handlerOn tracer (EvChainError meta (toException (Error "boom"))))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( startOutcome
        , endOutcome
        , errorOutcome
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 7: onChainStart with the tracer in the config, then chainEnd" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        tracer = rootListenersTracer listeners
        config = defaultRunnableConfig { callbacks = [tracer] } :: RunnableConfig CallbackHandler
    diagnose "probe7" $ do
      manager <-
        try (onChainStart (configCallbackManager config) defaultStartOptions
              (object [ "name" .= (String "MyRun") ]) chainInput)
      endOutcome <-
        case manager of
          Right m -> try (chainEnd m (String "foo"))
          Left failure -> pure (Left failure)
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( case manager of
            Right m -> Just (show (runManagerId m))
            Left _ -> Nothing
          , endOutcome
          , length startEvents, length endEvents, length errorEvents
          , showRuns startEvents, showRuns endEvents, showRuns errorEvents
          )
  it "probe 8: onChainStart with the tracer in the config, then chainError" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        tracer = rootListenersTracer listeners
        config = defaultRunnableConfig { callbacks = [tracer] } :: RunnableConfig CallbackHandler
    diagnose "probe8" $ do
      manager <-
        try (onChainStart (configCallbackManager config) defaultStartOptions
              (object [ "name" .= (String "MyRun") ]) chainInput)
      errorOutcome <-
        case manager of
          Right m -> try (chainError m (toException (Error "boom")))
          Left failure -> pure (Left failure)
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( case manager of
            Right m -> Just (show (runManagerId m))
            Left _ -> Nothing
          , errorOutcome
          , length startEvents, length endEvents, length errorEvents
          , showRuns startEvents, showRuns endEvents, showRuns errorEvents
          )
  it "probe 9: raw withChainRun, success, tracer alone in the config" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        tracer = rootListenersTracer listeners
        config = defaultRunnableConfig { callbacks = [tracer] } :: RunnableConfig CallbackHandler
    diagnose "probe9" $ do
      result <-
        try (withChainRun config "MyRun" (toJSON chainInput) Nothing
              (\_manager _config -> pure (String "foo") :: IO Value))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 10: raw withChainRun, failing body, tracer alone in the config" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        tracer = rootListenersTracer listeners
        config = defaultRunnableConfig { callbacks = [tracer] } :: RunnableConfig CallbackHandler
    diagnose "probe10" $ do
      result <-
        try (withChainRun config "MyRun" (toJSON chainInput) Nothing
              (\_manager _config -> (throwIO (Error "boom")) :: IO Value))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 11: withListeners, success, trivial inner, no callbacks" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler identityStep)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    diagnose "probe11" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )
  it "probe 12: withListeners, success, sequence inner, no callbacks" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    diagnose "probe12" $ do
      result <- try (pure (invoke wrapped config chainInput))
      startEvents <- readIORef startRef
      endEvents <- readIORef endRef
      errorEvents <- readIORef errorRef
      pure
        ( result
        , length startEvents, length endEvents, length errorEvents
        , showRuns startEvents, showRuns endEvents, showRuns errorEvents
        )

-- | Show the runs of one ref, one per line.
showRuns :: [Run] -> String
showRuns runs = unlines (map showRun runs)
