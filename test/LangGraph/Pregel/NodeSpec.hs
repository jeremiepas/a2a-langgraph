module LangGraph.Pregel.NodeSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Pregel.Node
import LangGraph.Types
  ( Command (..)
  , Goto (GotoNodes)
  , Value
  )
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A command that carries only an update.
updateCommand :: Value -> Command
updateCommand v =
  Command
    { commandGraph = Nothing
    , commandUpdate = Just v
    , commandResume = Nothing
    , commandGoto = GotoNodes []
    }

-- | A body that adds one to a numeric input.
incBody :: NodeBody
incBody input _ = pure $ case input of
  Aeson.Number n -> NodeUpdate (Aeson.Number (n + 1))
  other -> NodeUpdate other

spec :: Spec
spec = describe "LangGraph.Pregel.Node" $ do
  it "builds a node with every field" $ do
    written <- newIORef ([] :: [Value])
    let node =
          (mkNode "one" (NodeMany ["input", "total"]) ["input"] incBody)
            { nodeMapper = Just id
            , nodeWriters = [\v _ -> modifyIORef written (v :)]
            , nodeTags = ["t"]
            , nodeMetadata = Map.fromList [("k", Aeson.Bool True)]
            , nodeErrorHandler = Just "handler"
            , nodeSubgraphs = ["sub"]
            }
    nodeName node `shouldBe` "one"
    nodeChannels node `shouldBe` NodeMany ["input", "total"]
    nodeChannelNames (nodeChannels node) `shouldBe` ["input", "total"]
    nodeTriggers node `shouldBe` ["input"]
    length (nodeRetryPolicies node) `shouldBe` 0
    fmap (const ()) (nodeCachePolicy node) `shouldBe` Nothing
    nodeTimeout node `shouldBe` Nothing
    nodeTags node `shouldBe` ["t"]
    nodeMetadata node `shouldBe` Map.fromList [("k", Aeson.Bool True)]
    nodeErrorHandler node `shouldBe` Just "handler"
    nodeSubgraphs node `shouldBe` ["sub"]
    result <- nodeBody node (Aeson.toJSON (2 :: Int)) defaultRunConfig
    result `shouldBe` NodeUpdate (Aeson.toJSON (3 :: Int))
    mapM_ (\w -> w (Aeson.toJSON (3 :: Int)) defaultRunConfig) (nodeWriters node)
    readIORef written >>= (`shouldBe` [Aeson.toJSON (3 :: Int)])
    fmap (const ()) (nodeMapper node) `shouldBe` Just ()

  it "a single-channel node receives the channel value" $ do
    let node = mkNode "n" (NodeSingle "input") ["input"] incBody
        input = nodeInput node (Map.fromList [("input", Aeson.toJSON (2 :: Int))])
    input `shouldBe` Aeson.toJSON (2 :: Int)
    result <- nodeBody node input defaultRunConfig
    result `shouldBe` NodeUpdate (Aeson.toJSON (3 :: Int))

  it "a multi-channel node receives a map" $ do
    let node = mkNode "n" (NodeMany ["input", "total"]) ["input"] incBody
        values = Map.fromList [("input", Aeson.toJSON (2 :: Int)), ("total", Aeson.toJSON (0 :: Int))]
    nodeInput node values
      `shouldBe` object ["input" .= (2 :: Int), "total" .= (0 :: Int)]

  it "a multi-channel node writes the sum on each invocation" $ do
    let sumBody input _ = pure $ case input of
          Aeson.Object o
            | Just (Aeson.Number a) <- KeyMap.lookup "input" o
            , Just (Aeson.Number b) <- KeyMap.lookup "total" o ->
                NodeUpdate (Aeson.Number (a + b))
          other -> NodeUpdate other
        node = mkNode "n" (NodeMany ["input", "total"]) ["input"] sumBody
        vals i t = Map.fromList [("input", Aeson.toJSON (i :: Int)), ("total", Aeson.toJSON (t :: Int))]
    first <- adaptNodeResult node (vals 2 0) defaultRunConfig
    first `shouldBe` [NodeUpdate (Aeson.toJSON (2 :: Int))]
    second <- adaptNodeResult node (vals 3 2) defaultRunConfig
    second `shouldBe` [NodeUpdate (Aeson.toJSON (5 :: Int))]

  it "adaptNodeResult runs the mapper before the body and flattens the result" $ do
    let body input _ = pure (NodeResults [NodeUpdate input, NodeResults [NodeUpdate input]])
        node =
          (mkNode "n" (NodeSingle "input") ["input"] body)
            { nodeMapper = Just (const (Aeson.String "mapped")) }
    result <- adaptNodeResult node (Map.fromList [("input", Aeson.Null)]) defaultRunConfig
    result `shouldBe` replicate 2 (NodeUpdate (Aeson.String "mapped"))

  it "the mapper sees the assembled input" $ do
    let node =
          (mkNode "n" (NodeSingle "input") ["input"] incBody)
            { nodeMapper = Just (const (Aeson.String "mapped")) }
    nodeInput node (Map.fromList [("input", Aeson.Null)]) `shouldBe` Aeson.String "mapped"

  it "a write to the subscribed channel schedules the next node" $ do
    written <- newIORef ([] :: [Text])
    let writeTo names _ _ = modifyIORef written (++ names)
        one =
          (mkNode "one" (NodeSingle "input") ["input"] incBody)
            { nodeWriters = [writeTo ["between", "output"]] }
        two = mkNode "two" (NodeSingle "between") ["between"] incBody
        nodes = [one, two]
    map nodeName (triggeredNodes ["input"] nodes) `shouldBe` ["one"]
    r <- nodeBody one (Aeson.toJSON (2 :: Int)) defaultRunConfig
    r `shouldBe` NodeUpdate (Aeson.toJSON (3 :: Int))
    mapM_ (\w -> w (Aeson.toJSON (3 :: Int)) defaultRunConfig) (nodeWriters one)
    step1 <- readIORef written
    step1 `shouldBe` ["between", "output"]
    map nodeName (triggeredNodes step1 nodes) `shouldBe` ["two"]
    length (triggeredNodes [] nodes) `shouldBe` 0

  it "a read-only channel does not trigger" $ do
    let one = mkNode "one" (NodeMany ["input", "total"]) ["input"] incBody
        values = Map.fromList [("input", Aeson.toJSON (2 :: Int)), ("total", Aeson.toJSON (0 :: Int))]
    nodeTriggered ["total"] one `shouldBe` False
    nodeTriggered ["input"] one `shouldBe` True
    nodeInput one values
      `shouldBe` object ["input" .= (2 :: Int), "total" .= (0 :: Int)]

  it "a list of a command and an update is applied in order" $ do
    let cmd = NodeCommand (updateCommand (object ["foo" .= ("a" :: String)]))
        upd = NodeUpdate (object ["foo" .= ("b" :: String)])
        result = NodeResults [cmd, upd]
    nodeResultWrites result `shouldBe` [cmd, upd]

  it "a list over a list state appends both entries" $ do
    let cmd = NodeCommand (updateCommand (Aeson.toJSON ["a" :: String]))
        upd = NodeUpdate (Aeson.toJSON ["b" :: String])
    nodeResultWrites (NodeResults [cmd, upd]) `shouldBe` [cmd, upd]

  it "a list of one equals the single form and nested lists flatten" $ do
    let upd = NodeUpdate Aeson.Null
    nodeResultWrites (NodeResults [upd]) `shouldBe` nodeResultWrites upd
    nodeResultWrites (NodeResults [NodeResults [upd, upd], upd]) `shouldBe` [upd, upd, upd]
