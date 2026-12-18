{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Pregel.RunnerSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import LangGraph.Concurrency (waitAsync)
import LangGraph.Pregel.Executor (SubmitFlags (..), withBackgroundExecutor)
import LangGraph.Pregel.Node (NodeResult (..))
import LangGraph.Pregel.Runner (PregelExecutableTask (..), PregelRunner (..), TickOptions (..))
import LangGraph.Retry (defaultRetryPolicy)
import LangGraph.Types (CacheKey (..), PathSegment (..), RetryPolicy (..), configTags)
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | A task with the given identifier and path, every other field set to a
-- distinct value.
mkTask :: Text -> [PathSegment] -> IO PregelExecutableTask
mkTask ident path = do
  writes <- newIORef [("chan", Aeson.toJSON (1 :: Int))]
  pure
    PregelExecutableTask
      { execTaskName = "node"
      , execTaskInput = Aeson.toJSON ("in" :: Text)
      , execTaskProc = \input _ -> pure (NodeUpdate input)
      , execTaskWrites = writes
      , execTaskConfig = defaultRunConfig {configTags = ["t"]}
      , execTaskTriggers = ["trig"]
      , execTaskRetryPolicies = [defaultRetryPolicy {retryMaxAttempts = 2}]
      , execTaskCacheKey = Just (CacheKey "key")
      , execTaskId = ident
      , execTaskPath = path
      , execTaskWriters = [\_ _ -> pure ()]
      , execTaskSubgraphs = ["sub"]
      }

-- | Read every field of a task back and check it against the expected identifier and path.
checkTask :: Text -> [PathSegment] -> PregelExecutableTask -> IO ()
checkTask ident path t = do
  execTaskName t `shouldBe` "node"
  execTaskInput t `shouldBe` Aeson.toJSON ("in" :: Text)
  r <- execTaskProc t (execTaskInput t) (execTaskConfig t)
  r `shouldBe` NodeUpdate (Aeson.toJSON ("in" :: Text))
  readIORef (execTaskWrites t) `shouldReturn` [("chan", Aeson.toJSON (1 :: Int))]
  configTags (execTaskConfig t) `shouldBe` ["t"]
  execTaskTriggers t `shouldBe` ["trig"]
  map retryMaxAttempts (execTaskRetryPolicies t) `shouldBe` [2]
  execTaskCacheKey t `shouldBe` Just (CacheKey "key")
  execTaskId t `shouldBe` ident
  execTaskPath t `shouldBe` path
  length (execTaskWriters t) `shouldBe` 1
  execTaskSubgraphs t `shouldBe` ["sub"]

spec :: Spec
spec = describe "LangGraph.Pregel.Runner" $ do
  describe "PregelExecutableTask" $ do
    it "reads every field back from a pull task" $ do
      let path = [PathText "__pregel_pull", PathText "node"]
      t <- mkTask "pull-id" path
      checkTask "pull-id" path t
    it "reads every field back from a push task" $ do
      let path = [PathText "__pregel_push", PathInt 0]
      t <- mkTask "push-id" path
      checkTask "push-id" path t
  describe "TickOptions" $ do
    it "reads every field back" $ do
      let opts =
            TickOptions
              { tickTimeout = Just 1.5
              , tickRetryPolicies = [defaultRetryPolicy]
              , tickReraise = True
              , tickGetWaiter = Just (pure ())
              , tickScheduleTask = Nothing
              }
      tickTimeout opts `shouldBe` Just 1.5
      length (tickRetryPolicies opts) `shouldBe` 1
      tickReraise opts `shouldBe` True
      isJust (tickGetWaiter opts) `shouldBe` True
      isNothing (tickScheduleTask opts) `shouldBe` True
  describe "PregelRunner" $ do
    it "reads every field back" $ do
      written <- newIORef []
      finished <- newIORef []
      withBackgroundExecutor
        ( \submit -> do
            let runner =
                  PregelRunner
                    { runnerSubmit = submit
                    , runnerPutWrites = \ident ws -> modifyIORef' written ((ident, ws) :)
                    , runnerNodeFinished = Just (\n -> modifyIORef' finished (n :))
                    }
            runnerPutWrites runner "id" [("c", Aeson.Null)]
            mapM_ ($ "node") (runnerNodeFinished runner)
            h <- runnerSubmit runner (SubmitFlags False False) (pure (7 :: Int))
            waitAsync h
        )
        `shouldReturn` 7
      readIORef written `shouldReturn` [("id", [("c", Aeson.Null)])]
      readIORef finished `shouldReturn` ["node"]
