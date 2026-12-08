module LangChain.Core.Callbacks.RootListenersSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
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
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the root listeners: the start listener is called once, for
-- the first run only, with the root run and the configuration of the call.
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
          rootRun = sampleRun rootId Nothing
          childRun = sampleRun childId (Just rootId)
          listeners =
            RootListeners
              { listenersOnStart =
                  Just
                    ( \run callConfig ->
                        modifyIORef' startCallsRef ((run, callConfig) :)
                    )
              , listenersOnEnd = Nothing
              , listenersOnError = Nothing
              }
          tracer = rootListenersTracer config listeners
      tracerOnRunCreate tracer rootRun
      tracerOnRunCreate tracer childRun
      startCalls <- reverse <$> readIORef startCallsRef
      startCalls `shouldBe` [(rootRun, config)]

-- | A run with the given identifier and parent and no failure or output.
sampleRun :: RunId -> Maybe RunId -> Run
sampleRun identifier parent =
  Run
    { runId = identifier
    , runParentId = parent
    , runError = Nothing
    , runOutputs = Nothing
    , runChildRuns = []
    }
