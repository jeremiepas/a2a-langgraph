-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The in-memory delta channel history override, checked against the
-- delta-chain fixture derived from @_delta_fixtures.py@.
module LangGraph.Checkpoint.DeltaHistorySpec (spec) where

import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( ChannelVersion (..)
  , Checkpoint (..)
  , CheckpointConfig
  , CheckpointSaver (..)
  , CheckpointTuple (..)
  , DeltaChannelHistory (..)
  , MetadataValue (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId (..)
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

-- | The tests of the delta channel history walk, seed and write order.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Memory delta history" $ do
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
    saverDeltaHistory saver (last configs) []
      `shouldReturn` Right Map.empty

  it "treats a plain value before the delta channel as a seed" $ do
    saver <- newDeltaChainSaver
    let plainSeed =
          FixturePlain (MetaList [MetaInt 10, MetaInt 20, MetaInt 30])
        options =
          (fixtureOptions [1] 4)
            { deltaChainSnapshotValue = const plainSeed
            }
    configs <- buildDeltaChain saver options
    history <- historyAt saver configs 3 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [FixturePlain (MetaInt 2)]
    deltaHistorySeed history `shouldBe` Just plainSeed

  it "replays the seed ancestor's own writes" $ do
    saver <- newDeltaChainSaver
    let plainSeed = FixturePlain (MetaList [MetaInt 10, MetaInt 20])
        olderSeed = FixturePlain (MetaList [MetaInt 10])
        options =
          (fixtureOptions [0, 1] 4)
            { deltaChainSnapshotValue =
                \step -> if step == 0 then olderSeed else plainSeed
            , deltaChainWriteValue =
                \step ->
                  if step == 2
                    then FixturePlain (MetaText "after-seed")
                    else FixturePlain (MetaInt step)
            }
    configs <- buildDeltaChain saver options
    expectRight
      =<< saverPutWrites
        saver
        (configs !! 0)
        [("messages", FixturePlain (MetaText "older-than-seed"))]
        "task-older"
        ""
    expectRight
      =<< saverPutWrites
        saver
        (configs !! 1)
        [("messages", FixturePlain (MetaText "at-seed"))]
        "task-seed"
        ""
    expectRight
      =<< saverPutWrites
        saver
        (configs !! 3)
        [("messages", FixturePlain (MetaText "pending-at-head"))]
        "task-head"
        ""
    history <- historyAt saver configs 3 "messages"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [ FixturePlain (MetaText "at-seed")
                 , FixturePlain (MetaText "after-seed")
                 ]
    deltaHistorySeed history `shouldBe` Just plainSeed

  it "runs multiple channels with independent termination" $ do
    saver <- newDeltaChainSaver
    configs <- buildDeltaChain saver (fixtureOptions [0, 3] 6)
    seedTuple <- expectTuple =<< saverGetTuple saver (configs !! 1)
    let seedCheckpoint =
          (tupleCheckpoint seedTuple)
            { checkpointValues =
                Map.singleton "other" (FixturePlain (MetaText "other-seed"))
            , checkpointChannelVersions = Map.singleton "other" (VersionInt 1)
            }
    _ <-
      expectRight
        =<< saverPut
          saver
          (configs !! 0)
          seedCheckpoint
          (tupleMetadata seedTuple)
          (checkpointChannelVersions seedCheckpoint)
    expectRight
      =<< saverPutWrites
        saver
        (configs !! 2)
        [("other", FixturePlain (MetaText "other-2"))]
        "task-other-2"
        ""
    expectRight
      =<< saverPutWrites
        saver
        (configs !! 4)
        [("other", FixturePlain (MetaText "other-4"))]
        "task-other-4"
        ""
    histories <- historiesAt saver (configs !! 5) ["messages", "other"]
    messages <- historyFor "messages" histories
    other <- historyFor "other" histories
    map pendingValue (deltaHistoryWrites messages)
      `shouldBe` [FixturePlain (MetaInt 4)]
    deltaHistorySeed messages
      `shouldBe` Just (FixtureSnapshot (DeltaSnapshot (MetaInt 3)))
    map pendingValue (deltaHistoryWrites other)
      `shouldBe` [ FixturePlain (MetaText "other-2")
                 , FixturePlain (MetaText "other-4")
                 ]
    deltaHistorySeed other
      `shouldBe` Just (FixturePlain (MetaText "other-seed"))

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

-- | Read the memory saver's history of one channel at the checkpoint with the
-- given index in the stored chain.
historyAt ::
  CheckpointSaver DeltaFixtureValue ->
  [CheckpointConfig] ->
  Int ->
  Text ->
  IO (DeltaChannelHistory DeltaFixtureValue)
historyAt saver configs index channel = do
  histories <- historiesAt saver (configs !! index) [channel]
  historyFor channel histories

-- | Read the memory saver's histories of several channels at one checkpoint.
historiesAt ::
  CheckpointSaver DeltaFixtureValue ->
  CheckpointConfig ->
  [Text] ->
  IO (Map.Map Text (DeltaChannelHistory DeltaFixtureValue))
historiesAt saver config channels =
  expectRight =<< saverDeltaHistory saver config channels

-- | Look up one channel in a history map or fail the test.
historyFor ::
  Text ->
  Map.Map Text (DeltaChannelHistory v) ->
  IO (DeltaChannelHistory v)
historyFor channel histories =
  case Map.lookup channel histories of
    Nothing ->
      expectationFailure ("expected a history for channel " <> show channel)
        >> fail "unreachable after expectationFailure"
    Just history -> pure history

-- | Unwrap a stored checkpoint tuple or fail the test.
expectTuple ::
  Either SaverError (Maybe (CheckpointTuple DeltaFixtureValue)) ->
  IO (CheckpointTuple DeltaFixtureValue)
expectTuple result = do
  maybeTuple <- expectRight result
  case maybeTuple of
    Just tuple -> pure tuple
    Nothing -> fail "expected a checkpoint tuple, got no tuple"

-- | Unwrap a successful result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"
