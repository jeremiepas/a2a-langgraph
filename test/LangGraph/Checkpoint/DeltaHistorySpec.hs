-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The default delta channel history walk, checked against the delta-chain
-- fixture derived from @_delta_fixtures.py@.
module LangGraph.Checkpoint.DeltaHistorySpec (spec) where

import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig
  , CheckpointSaver (..)
  , DeltaChannelHistory (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , ThreadId (..)
  , defaultDeltaChannelHistory
  )
import LangGraph.Checkpoint.DeltaFixtures
  ( DeltaChainOptions (..)
  , DeltaFixtureValue (..)
  , buildDeltaChain
  , defaultDeltaChainOptions
  , newDeltaChainSaver
  )
import LangGraph.Checkpoint.Serde.Types (DeltaSnapshot (..))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  )

spec :: Spec
spec = describe "LangGraph.Checkpoint.defaultDeltaChannelHistory" $ do
  it "returns ancestor writes oldest first and excludes the target's writes" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0] 5)
    history <- historyAt saver configs 4 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [ FixturePlain (MetaInt 1)
                 , FixturePlain (MetaInt 2)
                 , FixturePlain (MetaInt 3)
                 ]
    deltaHistorySeed history
      `shouldBe` Just (FixtureSnapshot (DeltaSnapshot (MetaInt 0)))

  it "seeds from the nearest snapshot and returns only newer writes" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0, 3] 6)
    history <- historyAt saver configs 5 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [FixturePlain (MetaInt 4)]
    deltaHistorySeed history
      `shouldBe` Just (FixtureSnapshot (DeltaSnapshot (MetaInt 3)))

  it "returns no seed when the walk reaches the root" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [] 3)
    history <- historyAt saver configs 2 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [FixturePlain (MetaInt 0), FixturePlain (MetaInt 1)]
    deltaHistorySeed history `shouldBe` Nothing

  it "returns an empty map for an empty channel list" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0] 2)
    defaultDeltaChannelHistory saver (last configs) []
      `shouldReturn` Right Map.empty

  it "orders parallel writes by task path, not task id" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0] 3)
    let parent = configs !! 1
    expectRight
      =<< saverPutWrites
        saver
        parent
        [("messages", FixturePlain (MetaText "second"))]
        "task-a"
        "~pull, 02"
    expectRight
      =<< saverPutWrites
        saver
        parent
        [("messages", FixturePlain (MetaText "first"))]
        "task-z"
        "~pull, 01"
    history <- historyAt saver configs 2 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [ FixturePlain (MetaInt 1)
                 , FixturePlain (MetaText "first")
                 , FixturePlain (MetaText "second")
                 ]

  it "puts pathless writes before task-path writes" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0] 3)
    let parent = configs !! 1
    expectRight
      =<< saverPutWrites
        saver
        parent
        [("messages", FixturePlain (MetaText "from_input"))]
        "task-2"
        ""
    expectRight
      =<< saverPutWrites
        saver
        parent
        [("messages", FixturePlain (MetaText "from_node"))]
        "task-z"
        "~pull, a"
    history <- historyAt saver configs 2 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [ FixturePlain (MetaInt 1)
                 , FixturePlain (MetaText "from_input")
                 , FixturePlain (MetaText "from_node")
                 ]

-- | The fixture options for a chain whose snapshots and writes use the given
-- channel.
fixtureOptions :: [Int] -> Int -> DeltaChainOptions DeltaFixtureValue
fixtureOptions snapshots total =
  defaultDeltaChainOptions
    { deltaChainThreadId = Just (ThreadId "delta-history")
    , deltaChainChannel = "messages"
    , deltaChainSnapshotsAtSteps = snapshots
    , deltaChainTotalSteps = total
    }

-- | Read the default history of one channel at the checkpoint with the given
-- index in the stored chain.
historyAt ::
  CheckpointSaver DeltaFixtureValue ->
  [CheckpointConfig] ->
  Int ->
  Text ->
  IO (DeltaChannelHistory DeltaFixtureValue)
historyAt saver configs index channel = do
  histories <-
    expectRight
      =<< defaultDeltaChannelHistory saver (configs !! index) [channel]
  case Map.lookup channel histories of
    Nothing ->
      expectationFailure ("expected a history for channel " <> show channel)
        >> fail "unreachable after expectationFailure"
    Just history -> pure history

-- | Unwrap a successful result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"
