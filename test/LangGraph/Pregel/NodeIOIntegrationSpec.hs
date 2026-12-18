-- | One graph that combines the node layer: a node returning a list of a
-- command and an update, a conditional edge with a path map that reads the
-- state, two sends to the same node, and an entrypoint task whose result
-- survives an interrupt. A small driver in this module plays the part of the
-- loop, which is not built yet.
module LangGraph.Pregel.NodeIOIntegrationSpec (spec) where

import Control.Concurrent.STM (newTVarIO)
import Control.Exception (try)
import Control.Monad (forM, void)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Checkpoint.Serde.Types (tasksChannel)
import LangGraph.Func
import LangGraph.Graph.Branch
import LangGraph.Interrupt (InterruptContext (..), interrupt)
import LangGraph.Pregel.Call (mkTask, runTaskReusing)
import LangGraph.Pregel.Node
import LangGraph.Pregel.Read (ReadFn, channelRead, readChannel)
import LangGraph.Pregel.Write
import LangGraph.Types
  ( Command (..)
  , Goto (GotoNodes)
  , GraphError (GraphInterrupt)
  , Send (..)
  , Value
  )
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A JSON number.
int :: Int -> Value
int = Aeson.toJSON

-- | A JSON string.
str :: Text -> Value
str = Aeson.String

-- | The name of the state channel; its reducer appends.
stateChannel :: Text
stateChannel = "state"

-- | Apply an update to the state with the append reducer.
applyUpdate :: IORef [Value] -> Value -> IO ()
applyUpdate ref (Aeson.Array a) = modifyIORef ref (++ toList a)
applyUpdate ref v = modifyIORef ref (++ [v])

-- | Apply one flattened node result to the state, in order.
applyResult :: IORef [Value] -> NodeResult -> IO ()
applyResult ref (NodeUpdate v) = applyUpdate ref v
applyResult ref (NodeCommand c) = mapM_ (applyUpdate ref) (commandUpdate c)
applyResult ref (NodeResults rs) = mapM_ (applyResult ref) rs

-- | The read function of the driver over the state channel.
readState :: IORef [Value] -> ReadFn
readState ref _ names = do
  s <- readIORef ref
  pure (Map.fromList [(stateChannel, Aeson.toJSON s) | stateChannel `elem` names])

-- | A command that carries only an update and no goto.
updateCommand :: Value -> Command
updateCommand v =
  Command
    { commandGraph = Nothing
    , commandUpdate = Just v
    , commandResume = Nothing
    , commandGoto = GotoNodes []
    }

-- | Run a node on the current state: call its body, apply its results to the
-- state in order, then run its writers on each update.
runNode :: IORef [Value] -> Node -> IO ()
runNode ref node = do
  s <- readIORef ref
  results <- adaptNodeResult node (Map.fromList [(stateChannel, Aeson.toJSON s)]) defaultRunConfig
  mapM_ (applyResult ref) results
  mapM_
    (\r -> case r of NodeUpdate v -> mapM_ (\w -> w v defaultRunConfig) (nodeWriters node); _ -> pure ())
    results

-- | Node @a@ returns a command and an update.
nodeA :: Node
nodeA =
  mkNode "a" (NodeSingle stateChannel) [stateChannel] $ \_ _ ->
    pure (NodeResults [NodeCommand (updateCommand (Aeson.toJSON ["a" :: Text])), NodeUpdate (Aeson.toJSON ["b" :: Text])])

-- | Node @work@ appends @w@.
nodeWork :: Node
nodeWork = mkNode "work" (NodeSingle stateChannel) ["work"] $ \_ _ -> pure (NodeUpdate (Aeson.toJSON ["w" :: Text]))

-- | The node of a send value written to the task channel.
sentNode :: Value -> Maybe Text
sentNode (Aeson.Object o) = case KeyMap.lookup "node" o of
  Just (Aeson.String n) -> Just n
  _ -> Nothing
sentNode _ = Nothing

spec :: Spec
spec = describe "LangGraph.Pregel.NodeIOIntegration" $ do
  it "one graph combines a result list, a path map, two sends and a task surviving an interrupt" $ do
    state <- newIORef [str "0"]
    tasks <- newIORef []

    -- Step 1: node a returns a command and an update, applied in order.
    runNode state nodeA
    readIORef state >>= (`shouldBe` [str "0", str "a", str "b"])

    -- The conditional edge reads the state a left, through the read helper,
    -- and the path map translates its key.
    let route _ = do
          s <- readChannel (Just (readState state)) (channelRead (NodeSingle stateChannel))
          let long = case s of Aeson.Array a -> length a > 2; _ -> False
          pure [DestinationKey (if long then "go-long" else "go-short")]
        paths = PathMapNames (Map.fromList [("go-long", "fan"), ("go-short", "end")])
    routed <- runBranch (branchSpec route (Just paths)) Aeson.Null
    routed `shouldBe` [RoutedNode "fan"]

    -- Step 2: node fan sends twice to work.
    let packet = Send {sendNode = "work", sendArg = Aeson.Null, sendTimeout = Nothing}
        fan =
          (mkNode "fan" (NodeSingle stateChannel) [stateChannel] (\_ _ -> pure (NodeUpdate (Aeson.toJSON ["fan" :: Text]))))
            { nodeWriters =
                [\v _ -> void (doWrite (\ws -> modifyIORef tasks (++ ws)) (WriteSpec [WriteSend packet, WriteSend packet]) v)]
            }
    runNode state fan
    scheduled <- readIORef tasks
    map fst scheduled `shouldBe` [tasksChannel, tasksChannel]

    -- Step 3: the work node runs once per send.
    mapM_ (\(_, v) -> mapM_ (\n -> (n `shouldBe` "work") >> runNode state nodeWork) (sentNode v)) scheduled
    readIORef state
      >>= (`shouldBe` [str "0", str "a", str "b", str "fan", str "w", str "w"])

    -- An entrypoint task whose result survives an interrupt and its resume.
    counter <- newIORef (0 :: Int)
    saved <- newIORef []
    let double =
          mkTask "double" $ \v -> do
            modifyIORef counter (+ 1)
            pure (case v of Aeson.Number n -> Aeson.Number (n * 2); _ -> v)
        taskFor i = do
          ws <- fromMaybe [] . lookup i <$> readIORef saved
          runTaskReusing ws (\w -> modifyIORef saved (\s -> (i, w) : filter ((/= i) . fst) s)) double (int i)
        -- One invocation of the entrypoint with the answers given so far.
        invoke answers = do
          ctx <-
            InterruptContext "ep"
              <$> newTVarIO answers
              <*> pure Map.empty
              <*> newTVarIO 0
              <*> pure (\_ -> pure ())
          written <- newIORef []
          let node =
                newEntrypoint (entrypointOptions "ep") (\ws -> modifyIORef written (++ ws)) $ \_ -> do
                  rs <- forM [1, 2, 3] $ \i -> do
                    r <- taskFor i
                    a <- interrupt ctx r
                    pure [r, a]
                  pure (EntrypointReturn (Aeson.toJSON (concat rs)))
          r <- try $ do
            results <- adaptNodeResult node (Map.fromList [(startNode, Aeson.Null)]) defaultRunConfig
            mapM_ (\res -> case res of NodeUpdate v -> mapM_ (\w -> w v defaultRunConfig) (nodeWriters node); _ -> pure ()) results
          case r of
            Left (GraphInterrupt _) -> pure Nothing
            Left e -> fail (show e)
            Right () -> lookup endNode <$> readIORef written
    outcomes <- mapM invoke [[], [str "a"], [str "a", str "b"], [str "a", str "b", str "c"]]
    outcomes
      `shouldBe` [ Nothing
                 , Nothing
                 , Nothing
                 , Just (Aeson.toJSON [int 2, str "a", int 4, str "b", int 6, str "c"])
                 ]
    -- The task ran once per input, not once per invocation.
    readIORef counter >>= (`shouldBe` 3)
