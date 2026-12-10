module LangChain.Core.Callbacks.RootListenersSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A successful call calls the start and end listeners once
-- * A failing call calls the error listener
-- * A child run calls no listener

import Data.Aeson (object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import LangChain.Core.Callbacks.Base (RunId (..))
import LangChain.Core.Callbacks.Config
  ( RunnableConfig (..)
  , defaultRunnableConfig
  )
import LangChain.Core.Callbacks.RootListeners
  ( RootListeners (..)
  , Run (..)
  , Tracer (..)
  , rootListenersTracer
  )
import LangChain.Core.Callbacks.TestSupport (sampleListenerRun)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the root listeners: the start listener is called once, for
-- the first run only, with the root run and the configuration of the call; the
-- end listener is called once when the root run ends without an error; the
-- error listener is called once when it ends with one and the end listener
-- stays silent; a run that is not the root calls no listener.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.RootListeners" $ do
  describe "rootListenersTracer" $ do
    it "calls the start listener once with the root run and configuration" $ do
      startCallsRef <- newIORef []
      let rootId = RunId "00000000-0000-0000-0000-000000000007"
          childId = RunId "00000000-0000-0000-0000-000000000008"
          config =
            defaultRunnableConfig
              { rcRunId = Just rootId
              , rcTags = ["alpha"]
              }
          rootRun = sampleListenerRun rootId Nothing
          childRun = sampleListenerRun childId (Just rootId)
          listeners =
            RootListeners
              { listenersOnStart = recordingListener startCallsRef
              , listenersOnEnd = Nothing
              , listenersOnError = Nothing
              }
          tracer = rootListenersTracer config listeners
      tracerOnRunCreate tracer rootRun
      tracerOnRunCreate tracer childRun
      startCalls <- reverse <$> readIORef startCallsRef
      startCalls `shouldBe` [(rootRun, config)]

    it "calls the end listener once when the root run ends without an error" $ do
      endCallsRef <- newIORef []
      let rootId = RunId "00000000-0000-0000-0000-000000000007"
          config = defaultRunnableConfig {rcRunId = Just rootId}
          rootRun = sampleListenerRun rootId Nothing
          endedRoot = rootRun {runOutputs = Just (object ["result" .= (2 :: Int)])}
          listeners =
            RootListeners
              { listenersOnStart = Nothing
              , listenersOnEnd = recordingListener endCallsRef
              , listenersOnError = Nothing
              }
          tracer = rootListenersTracer config listeners
      tracerOnRunCreate tracer rootRun
      tracerOnRunUpdate tracer endedRoot
      endCalls <- reverse <$> readIORef endCallsRef
      endCalls `shouldBe` [(endedRoot, config)]

    it "calls the error listener once and leaves the end listener silent when the root run fails" $ do
      endCallsRef <- newIORef []
      errorCallsRef <- newIORef []
      let rootId = RunId "00000000-0000-0000-0000-000000000007"
          config = defaultRunnableConfig {rcRunId = Just rootId}
          rootRun = sampleListenerRun rootId Nothing
          failedRoot = rootRun {runError = Just "boom"}
          listeners =
            RootListeners
              { listenersOnStart = Nothing
              , listenersOnEnd = recordingListener endCallsRef
              , listenersOnError = recordingListener errorCallsRef
              }
          tracer = rootListenersTracer config listeners
      tracerOnRunCreate tracer rootRun
      tracerOnRunUpdate tracer failedRoot
      endCalls <- reverse <$> readIORef endCallsRef
      errorCalls <- reverse <$> readIORef errorCallsRef
      endCalls `shouldBe` []
      errorCalls `shouldBe` [(failedRoot, config)]

    it "calls no listener for a child run" $ do
      endCallsRef <- newIORef []
      errorCallsRef <- newIORef []
      let rootId = RunId "00000000-0000-0000-0000-000000000007"
          childId = RunId "00000000-0000-0000-0000-000000000008"
          config = defaultRunnableConfig {rcRunId = Just rootId}
          rootRun = sampleListenerRun rootId Nothing
          endedRoot = rootRun {runOutputs = Just (object ["result" .= (2 :: Int)])}
          childRun = sampleListenerRun childId (Just rootId)
          failedChild = childRun {runError = Just "child boom"}
          endedChild = childRun {runOutputs = Just (object ["ok" .= True])}
          listeners =
            RootListeners
              { listenersOnStart = Nothing
              , listenersOnEnd = recordingListener endCallsRef
              , listenersOnError = recordingListener errorCallsRef
              }
          tracer = rootListenersTracer config listeners
      tracerOnRunCreate tracer rootRun
      tracerOnRunCreate tracer childRun
      tracerOnRunUpdate tracer failedChild
      tracerOnRunUpdate tracer endedChild
      childEndCalls <- reverse <$> readIORef endCallsRef
      childErrorCalls <- reverse <$> readIORef errorCallsRef
      childEndCalls `shouldBe` []
      childErrorCalls `shouldBe` []
      tracerOnRunUpdate tracer endedRoot
      rootEndCalls <- reverse <$> readIORef endCallsRef
      rootErrorCalls <- reverse <$> readIORef errorCallsRef
      rootEndCalls `shouldBe` [(endedRoot, config)]
      rootErrorCalls `shouldBe` []

-- | A listener that records every call it receives.
recordingListener :: IORef [(Run, RunnableConfig)] -> Maybe (Run -> RunnableConfig -> IO ())
recordingListener callsRef =
  Just
    ( \run callConfig ->
        modifyIORef' callsRef ((run, callConfig) :)
    )
