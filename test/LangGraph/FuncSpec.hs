module LangGraph.FuncSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Foldable (toList)
import Data.IORef(modifyIORef, newIORef, readIORef, writeIORef)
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

  it "with a checkpointer previous is the last saved value" $ do
    written <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i ->
            pure . EntrypointReturn $
              object
                [ "current" .= entrypointInput i
                , "previous" .= entrypointPrevious i
                ]
        -- One invocation of the same thread: the checkpointer feeds the value
        -- saved on 'previousChannel' by the last invocation, if any.
        run input saved = do
          writeIORef written []
          invoke node ([(startNode, input)] ++ [(previousChannel, s) | Just s <- [saved]])
          readIORef written
        in1 = object ["a" .= ("1" :: Text)]
        in2 = object ["a" .= ("2" :: Text)]
        out1 = object ["current" .= in1, "previous" .= Aeson.Null]
        out2 = object ["current" .= in2, "previous" .= out1]
    first <- run in1 Nothing
    second <- run in2 (lookup previousChannel first)
    lookup endNode first `shouldBe` Just out1
    lookup previousChannel first `shouldBe` Just out1
    lookup endNode second `shouldBe` Just out2

  it "a generator is refused" $ do
    let result =
          checkedEntrypoint
            (FunctionShape {shapeIsGenerator = True, shapeParameterCount = 1})
            (entrypointOptions "ep")
            (\_ -> pure ())
            (pure . EntrypointReturn . entrypointInput)
    either Just (const Nothing) result `shouldBe` Just EntrypointGeneratorNotSupported
    maybe "" show (either Just (const Nothing) result)
      `shouldBe` "Generators are not supported in the functional API."

  it "a function with no parameter is refused" $ do
    let result =
          checkedEntrypoint
            (FunctionShape {shapeIsGenerator = False, shapeParameterCount = 0})
            (entrypointOptions "ep")
            (\_ -> pure ())
            (pure . EntrypointReturn . entrypointInput)
    either Just (const Nothing) result `shouldBe` Just EntrypointNoParameter

  it "the returned value and the saved value differ" $ do
    written <- newIORef []
    seen <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i -> do
            let previous = case entrypointPrevious i of
                  Just (Aeson.Array a) -> toList a
                  _ -> []
                msg = entrypointInput i
            modifyIORef seen (++ [entrypointPrevious i])
            pure
              EntrypointFinal
                { finalValue = Aeson.toJSON (length previous)
                , finalSave = Aeson.toJSON (previous ++ [msg])
                }
        run msg saved = do
          writeIORef written []
          invoke node ([(startNode, Aeson.String msg)] ++ [(previousChannel, s) | Just s <- [saved]])
          readIORef written
    first <- run "hello" Nothing
    second <- run "goodbye" (lookup previousChannel first)
    third <- run "definitely" (lookup previousChannel second)
    map (lookup endNode) [first, second, third]
      `shouldBe` [Just (Aeson.toJSON (0 :: Int)), Just (Aeson.toJSON (1 :: Int)), Just (Aeson.toJSON (2 :: Int))]
    seenPrevious <- readIORef seen
    seenPrevious
      `shouldBe` [ Nothing
                 , Just (Aeson.toJSON ["hello" :: Text])
                 , Just (Aeson.toJSON ["hello", "goodbye" :: Text])
                 ]
