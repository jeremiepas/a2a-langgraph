module LangGraph.Pregel.SubgraphSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Channels.Base (channelStored)
import LangGraph.Channels.Checkpoint (ChannelRestoreSpec (..), SomeChannel (..))
import LangGraph.Channels.LastValue (LastValue, newLastValue)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointNamespace (..)
  , CheckpointSaver (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , rootConfig
  , withAllowlist
  )
import LangGraph.Checkpoint.Memory (memoryCheckpointSaver, newMemorySaver)
import LangGraph.Checkpoint.Serde.Base (defaultSerdeConfig, dumpsTyped, loadsTyped, serdeTags)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Checkpoint.Serde.Types ()
import LangGraph.Errors (LangGraphError (EmptyChannel))
import LangGraph.Pregel.Graph
import LangGraph.Pregel.IO (ChannelSelector (..))
import LangGraph.Pregel.Loop (LoopInput (..))
import LangGraph.Types (ChannelUpdate (..), Value)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | The tests of subgraphs run as nested loops.
spec :: Spec
spec = describe "LangGraph.Pregel.Subgraph" $ do
  describe "subgraphNamespace" $
    it "gives the first call the namespace of the task and each later call a distinct level" $ do
      subgraphNamespace "inner:abc" "inner" 0 `shouldBe` "inner:abc"
      subgraphNamespace "inner:abc" "inner" 1 `shouldBe` "inner:abc|inner:1"
      subgraphNamespace "p|inner:abc" "inner" 2 `shouldBe` "p|inner:abc|inner:2"
  describe "runSubgraph" $
    it "runs a graph node as a nested loop under parent, node and task identifier" $ do
      saver <- newSaver
      seen <- newIORef ([] :: [(Text, Text)])
      let thread = rootConfig (ThreadId "sub")
          namespaceOf c = maybe "" unCheckpointNamespace (configNamespace c)
          leaf =
            GraphNode "leaf" ["input"] $ \context -> do
              config <- nodeSubgraphConfig context
              modifyIORef' seen (<> [("leaf", namespaceOf config)])
              pure [("output", Aeson.toJSON (1 :: Int))]
          child = pipeline saver [leaf]
          outer =
            GraphNode "inner" ["input"] $ \context -> do
              first <- runSubgraph child context (InputValue (Aeson.toJSON (2 :: Int)))
              second <- runSubgraph child context (InputValue (Aeson.toJSON (2 :: Int)))
              probe <- nodeSubgraphConfig context
              modifyIORef' seen (<> [("probe", namespaceOf probe)])
              pure [("output", Aeson.toJSON (child1 first + child1 second))]
          child1 r = fromMaybe 0 (Aeson.parseMaybe Aeson.parseJSON (invokeValue r)) :: Int
          parent = pipeline saver [outer]
      result <- invoke parent (defaultInvokeOptions thread) (InputValue (Aeson.toJSON (2 :: Int)))
      invokeValue result `shouldBe` Aeson.toJSON (2 :: Int)
      recorded <- readIORef seen
      let leaves = [n | ("leaf", n) <- recorded]
          probes = [n | ("probe", n) <- recorded]
      -- the first call runs under `inner:<id>`, a nested node under `inner:<id>|leaf:<id>`
      case leaves of
        [firstLeaf, secondLeaf] -> do
          let (level1, rest1) = Text.breakOn "|" firstLeaf
              (level2, rest2) = Text.breakOn "|" secondLeaf
          level1 `shouldSatisfy` Text.isPrefixOf "inner:"
          rest1 `shouldSatisfy` Text.isPrefixOf "|leaf:"
          -- the repeated call of the same task gets a distinct level
          level2 `shouldSatisfy` Text.isPrefixOf "inner:"
          rest2 `shouldSatisfy` Text.isPrefixOf "|inner:1|leaf:"
          firstLeaf `shouldSatisfy` (/= secondLeaf)
          -- the third namespace of the task shares the task prefix and takes the next index
          case probes of
            [probe] -> probe `shouldSatisfy` Text.isSuffixOf "|inner:2"
            _ -> fail "expected one probe"
          probes `shouldSatisfy` all (Text.isPrefixOf level1)
        _ -> fail "expected two leaf runs"
      -- the checkpoints of the child are saved under its own namespace, not the parent's
      case leaves of
        (firstLeaf : _) -> do
          let childNs = Text.intercalate "|" (init (Text.splitOn "|" firstLeaf))
          found <- saverGetTuple saver (thread {configNamespace = Just (CheckpointNamespace childNs)})
          case found of
            Right (Just _) -> pure ()
            _ -> fail "the child has no checkpoint under its namespace"
          rootFound <- saverGetTuple saver thread
          case rootFound of
            Right (Just _) -> pure ()
            _ -> fail "the parent has no checkpoint under the root namespace"
        [] -> fail "no leaf run"
  where
    pipeline saver nodes =
      Pregel
        { pregelNodes = nodes
        , pregelChannels = map intChannel ["input", "output"]
        , pregelInput = SelectOne "input"
        , pregelOutput = SelectOne "output"
        , pregelSaver = saver
        , pregelEncode = encodeInt
        , pregelInterruptBefore = Nothing
        , pregelInterruptAfter = Nothing
        , pregelWriters = defaultWriters
        }
    newSaver :: IO (CheckpointSaver Value)
    newSaver =
      withAllowlist (serdeTags (Proxy :: Proxy Value)) . memoryCheckpointSaver
        <$> newMemorySaver checkpointSerdeConfig
    decodeInt :: Value -> Either LangGraphError Int
    decodeInt v = case Aeson.fromJSON v of
      Aeson.Success n -> Right n
      Aeson.Error _ -> Left EmptyChannel
    intChannel :: Text -> SomeChannel Value
    intChannel name =
      SomeChannel
        ChannelRestoreSpec
          { restoreName = name
          , restoreChannel = newLastValue name :: LastValue Int
          , restoreNeedsHistory = False
          , restoreDecodeStored = decodeInt
          , restoreDecodeWrite = fmap ChannelUpdateValue . decodeInt
          }
    encodeInt :: SomeChannel Value -> Maybe Value
    encodeInt (SomeChannel sp) = do
      stored <- channelStored (restoreChannel sp)
      n <- either (const Nothing) Just (loadsTyped defaultSerdeConfig (dumpsTyped stored))
      Just (Aeson.toJSON (n :: Int))
