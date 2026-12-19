module LangGraph.Pregel.TaskStatusSpec (spec) where

import Control.Exception (displayException)
import Data.Aeson qualified as Aeson
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base (PendingWrite (..))
import LangGraph.Pregel.Algo (PlannedTask (..), PregelTaskWrites (..))
import LangGraph.Pregel.Constants (errorChannel, interruptChannel, noWritesChannel, nullTaskId, resumeChannel, returnChannel)
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.TaskStatus
import LangGraph.Types (PregelTask (..), Value)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

int :: Int -> Value
int = Aeson.toJSON

task :: Text -> PlannedTask
task tid = PlannedTask tid "" (PregelTaskWrites [] tid [] []) Nothing

w :: Text -> Text -> Value -> PendingWrite Value
w = PendingWrite

spec :: Spec
spec = describe "LangGraph.Pregel.TaskStatus" $ do
  let out = SelectMany ["value"]

  it "a task result is its return write" $ do
    let ts = tasksWithWrites out False [w "t" "value" (int 1), w "t" returnChannel (int 9)] [task "t"]
    map pregelTaskResult ts `shouldBe` [Just (int 9)]

  it "a task result is its output writes when it has no return write" $ do
    let ts = tasksWithWrites out False [w "t" "value" (int 2), w "t" "other" (int 5)] [task "t"]
    map pregelTaskResult ts `shouldBe` [Just (Aeson.object ["value" Aeson..= int 2])]

  it "a repeated channel becomes a writes list" $ do
    let ts = tasksWithWrites out False [w "t" "value" (int 2), w "t" "value" (int 3)] [task "t"]
    map pregelTaskResult ts
      `shouldBe` [Just (Aeson.object ["value" Aeson..= Aeson.object ["$writes" Aeson..= [int 2, int 3]]])]

  it "a task without an output write reads unfinished and reports its error" $ do
    let pending = [w "t" errorChannel (Aeson.String "boom"), w "t" resumeChannel (int 1), w nullTaskId "value" (int 7)]
        ts = tasksWithWrites out False pending [task "t"]
        statuses = readTaskStatuses pending
    map pregelTaskResult ts `shouldBe` [Nothing]
    map (fmap displayException . pregelTaskError) ts `shouldBe` [Just "boom"]
    Map.keys statuses `shouldBe` ["t"]
    fmap taskFinished (Map.lookup "t" statuses) `shouldBe` Just False

  it "a finished task has a result and no pending interrupt" $ do
    let pending = [w "t" interruptChannel (Aeson.toJSON [Aeson.object ["value" Aeson..= int 1]]), w "t" noWritesChannel Aeson.Null]
        live = tasksWithWrites out True pending [task "t"]
        past = tasksWithWrites out False pending [task "t"]
    map (length . pregelTaskInterrupts) live `shouldBe` [0]
    map (length . pregelTaskInterrupts) past `shouldBe` [1]
    map pregelTaskResult past `shouldSatisfy` (/= [Nothing])
