-- | Tests for the lifecycle listeners of a runnable: the start, end and error
-- listeners fire once for the run of the whole wrapped runnable, the run is
-- named after the wrapped chain, and the listeners fire inside a chain group
-- without replacing the callbacks already present in the configuration.
module LangChain.Core.Runnables.ListenersSpec (spec) where

import Control.Exception (fromException)
import Data.Aeson (Value (..), object, (.=))
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import LangChain.Core.Runnables.Base
  ( Runnable (..)
  , ValueRunnable
  , fromFunction
  , invoke
  , runnableSequence
  , sequenceToValue
  , RootListeners (..)
  , Run (..)
  , withListeners
  )
import LangChain.Core.Runnables.Callbacks
  ( CallbackEvent (EvChainEnd, EvChainStart)
  , CallbackHandler (..)
  , EventMeta (..)
  , RunId (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Runnables.Config
  ( Error (..)
  , RunnableConfig (..)
  , defaultRunnableConfig
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A value step that returns its input unchanged, standing in for a prompt.
identityStep :: ValueRunnable
identityStep = fromFunction id :: ValueRunnable

-- | A value step that returns "foo", standing in for a chat model.
chatStep :: ValueRunnable
chatStep = fromFunction (const (String "foo")) :: ValueRunnable

-- | A sequence of the prompt and the chat model, as a value runnable.
promptChatChain :: ValueRunnable
promptChatChain = sequenceToValue (runnableSequence [identityStep, chatStep])

-- | The input of the chain, as in the scenario of the spec.
chainInput :: Value
chainInput = object [ "question" .= (String "Who are you?") ]

-- | A value runnable adapted to the callback-handler configuration type, so it
-- can be given a configuration that carries the callbacks of a run. The inner
-- runnable is invoked with the configuration stripped of its callbacks, so it
-- runs as a value runnable; the callbacks of the surrounding run are observed by
-- the callbacks of the configuration, not by the inner runnable's step.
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

-- | Whether an event is the start of a chain run.
isChainStart :: CallbackEvent -> Bool
isChainStart (EvChainStart {}) = True
isChainStart _ = False

-- | Whether an event is the end of a chain run.
isChainEnd :: CallbackEvent -> Bool
isChainEnd (EvChainEnd {}) = True
isChainEnd _ = False

-- | Build the listeners that record the runs they are given into the given
-- refs.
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

spec :: Spec
spec = describe "the lifecycle listeners" $ do
  it "fires the start and end listeners once, with the run named RunnableSequence" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    invoke wrapped config chainInput `shouldBe` Right (String "foo")
    startEvents <- readIORef startRef
    endEvents <- readIORef endRef
    errorEvents <- readIORef errorRef
    length startEvents `shouldBe` 1
    length endEvents `shouldBe` 1
    length errorEvents `shouldBe` 0
    case startEvents of
      [startRun] -> runName startRun `shouldBe` "RunnableSequence"
      _ -> pure ()
    case endEvents of
      [endRun] -> runOutput endRun `shouldBe` Just (String "foo")
      _ -> pure ()
  it "fires the error listener with the failure, and not the end listener" $ do
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let listeners = recordingListeners startRef endRef errorRef
        failing :: ValueRunnable
        failing =
          Runnable
            (Nothing :: Maybe (RunnableConfig ()))
            (\_input _config -> Left (Error "boom"))
            Nothing
            Nothing
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler failing)
        config = defaultRunnableConfig :: RunnableConfig CallbackHandler
    invoke wrapped config chainInput `shouldBe` Left (Error "boom")
    startEvents <- readIORef startRef
    endEvents <- readIORef endRef
    errorEvents <- readIORef errorRef
    length startEvents `shouldBe` 1
    length endEvents `shouldBe` 0
    length errorEvents `shouldBe` 1
    case errorEvents of
      [errorRun] -> case runError errorRun of
        Just failure -> fromException failure `shouldBe` Just (Error "boom")
        Nothing -> pure ()
      _ -> pure ()
    case startEvents of
      [startRun] -> runOutput startRun `shouldBe` Nothing
      _ -> pure ()
  it "fires the listeners once inside a chain group" $ do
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
    invoke wrapped config chainInput `shouldBe` Right (String "foo")
    startEvents <- readIORef startRef
    endEvents <- readIORef endRef
    recorded <- readIORef events
    length startEvents `shouldBe` 1
    length endEvents `shouldBe` 1
    case startEvents of
      [startRun] -> runName startRun `shouldBe` "RunnableSequence"
      _ -> pure ()
    case [meta | EvChainStart meta _ _ <- recorded] of
      [meta] -> eventParentRunId meta `shouldBe` Just (RunId "group")
      _ -> pure ()
  it "keeps the callbacks already present in the configuration" $ do
    events <- newIORef ([] :: [CallbackEvent])
    startRef <- newIORef ([] :: [Run])
    endRef <- newIORef ([] :: [Run])
    errorRef <- newIORef ([] :: [Run])
    let handler = recordingHandler events
        listeners = recordingListeners startRef endRef errorRef
        wrapped = withListeners "RunnableSequence" listeners (asCallbackHandler promptChatChain)
        config = defaultRunnableConfig { callbacks = [handler] } :: RunnableConfig CallbackHandler
    invoke wrapped config chainInput `shouldBe` Right (String "foo")
    recorded <- readIORef events
    startEvents <- readIORef startRef
    endEvents <- readIORef endRef
    length [event | event <- recorded, isChainStart event] `shouldBe` 1
    length [event | event <- recorded, isChainEnd event] `shouldBe` 1
    length startEvents `shouldBe` 1
    length endEvents `shouldBe` 1
