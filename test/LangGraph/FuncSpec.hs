module LangGraph.FuncSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Func
import LangGraph.Graph.Branch (endNode, startNode)
import LangGraph.Pregel.Node (Node (..), NodeResult (..), adaptNodeResult)
import LangGraph.Types (Value)
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Run the node once on the given channel values and apply its writers to
-- each update it returns.
invoke :: Node -> [(Text, Value)] -> IO ()
invoke node values = do
  results <- adaptNodeResult node (Map.fromList values) defaultRunConfig
  mapM_ apply results
  where
    apply (NodeUpdate v) = mapM_ (\w -> w v defaultRunConfig) (nodeWriters node)
    apply _ = pure ()

spec :: Spec
spec = describe "LangGraph.Func" $ do
  it "without a checkpointer previous is always absent" $ do
    written <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i ->
            pure . EntrypointReturn $
              object
                [ "current" .= entrypointInput i
                , "previous" .= entrypointPrevious i
                ]
        input = object ["a" .= ("1" :: Text)]
        expected = object ["current" .= input, "previous" .= Aeson.Null]
        run = do
          writeIORef written []
          invoke node [(startNode, input)]
          readIORef written
    -- Two invocations with no value on the previous channel.
    first <- run
    second <- run
    lookup endNode first `shouldBe` Just expected
    lookup endNode second `shouldBe` Just expected
    nodeTriggers node `shouldBe` [startNode]
