module LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistorySpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointSaver
  , DeltaChannelHistory (..)
  , PendingWrite (..)
  , ThreadId
  , checkpointSerdeConfig
  , saverDeltaHistory
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeltaChannelHistory)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistory
  ( deltaChannelHistoryChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( buildDeltaChain
  , generateConfig
  , generateMetadata
  , putTestCheckpoint
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (valueInt, valueList, valueText)
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The @delta_channel_history@ checks and the behavior of the scenarios they
-- pin.
spec :: Spec
spec = describe "delta_channel_history" $ do
  it "Writes are returned oldest first" $ do
    saver <- newTestSaver
    thread <- freshThread
    configs <-
      expectRight
        =<< buildDeltaChain saver (Just thread) Nothing "ch" [0] 5
    history <- expectChannelHistory saver (last configs) "ch"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [valueInt 1, valueInt 2, valueInt 3]

  it "The seed is the nearest stored value" $ do
    saver <- newTestSaver
    thread <- freshThread
    configs <-
      expectRight
        =<< buildDeltaChain saver (Just thread) Nothing "ch" [0, 3] 6
    history <- expectChannelHistory saver (last configs) "ch"
    deltaHistorySeed history `shouldBe` Just (valueInt 3)
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [valueInt 4]

  it "Two channels stop at their own stored value" $ do
    saver <- newTestSaver
    thread <- freshThread
    configs <-
      storeCustomChain saver thread 4 $ \step ->
        ( Map.fromList
            ( [("a", valueInt step) | step == 1]
                <> [("b", valueInt step) | step == 3]
            )
        , [("a", valueInt step), ("b", valueInt step)]
        )
    histories <-
      expectRight
        =<< saverDeltaHistory saver (last configs) ["a", "b"]
    let values channel =
          maybe
            []
            (map pendingValue . deltaHistoryWrites)
            (Map.lookup channel histories)
    values "a" `shouldBe` [valueInt 1, valueInt 2, valueInt 3]
    values "b" `shouldBe` [valueInt 3]

  it "The seed ancestor's own writes are replayed" $ do
    saver <- newTestSaver
    thread <- freshThread
    let valuesByStep =
          Map.fromList [(0, valueList [10]), (1, valueList [10, 20])]
        writeAt 0 = valueText "older-than-seed"
        writeAt 1 = valueText "at-seed"
        writeAt 2 = valueText "after-seed"
        writeAt _ = valueText "pending-at-head"
    configs <-
      storeCustomChain saver thread 3 $ \step ->
        ( Map.fromList
            ( maybe
                []
                (\value -> [("ch", value)])
                (Map.lookup step valuesByStep)
            )
        , [("ch", writeAt step)]
        )
    history <- expectChannelHistory saver (last configs) "ch"
    deltaHistorySeed history `shouldBe` Just (valueList [10, 20])
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [valueText "at-seed", valueText "after-seed"]

  it "Parallel writes replay by task path" $ do
    saver <- newTestSaver
    thread <- freshThread
    configs <-
      expectRight
        =<< buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
    let stepOne = configs !! 1
        target = configs !! 2
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stepOne
          [("ch", valueText "second")]
          taskIdSortsFirst
          "~pull, 02"
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stepOne
          [("ch", valueText "first")]
          taskIdSortsLast
          "~pull, 01"
    history <- expectChannelHistory saver target "ch"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [valueInt 1, valueText "first", valueText "second"]

  it "orders pathless writes first" $ do
    saver <- newTestSaver
    thread <- freshThread
    configs <-
      expectRight
        =<< buildDeltaChain saver (Just thread) Nothing "ch" [0] 3
    let stepOne = configs !! 1
        target = configs !! 2
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stepOne
          [("ch", valueText "from_node")]
          taskIdSortsFirst
          "~pull, a"
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stepOne
          [("ch", valueText "from_input")]
          taskIdSortsLast
          ""
    history <- expectChannelHistory saver target "ch"
    map pendingValue (deltaHistoryWrites history)
      `shouldBe` [valueInt 1, valueText "from_input", valueText "from_node"]

  it "holds 10 delta_channel_history checks and the in-memory saver passes all of them" $ do
    let checks = deltaChannelHistoryChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 10
    length (nub (map checkName checks)) `shouldBe` 10
    map checkCapability checks `shouldBe` replicate 10 CapDeltaChannelHistory
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 10 Nothing

-- | Store one checkpoint of a custom chain with its optional values and writes.
storeStep ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointConfig ->
  Int ->
  Map.Map Text Text ->
  [(Text, Text)] ->
  IO CheckpointConfig
storeStep saver thread parent step values writes = do
  let versions = Map.map (const (VersionInt (step + 1))) values
      metadata = (generateMetadata Map.empty) {metadataStep = Just step}
  config <-
    expectRight
      =<< putTestCheckpoint
        saver
        (Just thread)
        Nothing
        parent
        (if Map.null values then Nothing else Just values)
        (if Map.null versions then Nothing else Just versions)
        (Just metadata)
        (if Map.null versions then Nothing else Just versions)
  case writes of
    [] -> pure ()
    _ -> do
      _ <-
        expectRight
          =<< saverPutWrites
            saver
            config
            writes
            (stepTaskId step)
            ""
      pure ()
  pure config

-- | Store a custom chain of checkpoints and return their configurations, oldest
-- first.
storeCustomChain ::
  CheckpointSaver Text ->
  ThreadId ->
  Int ->
  (Int -> (Map.Map Text Text, [(Text, Text)])) ->
  IO [CheckpointConfig]
storeCustomChain saver thread lastStep plan =
  go Nothing 0 []
  where
    go parent step stored
      | step > lastStep = pure (reverse stored)
      | otherwise = do
          let (values, writes) = plan step
          config <- storeStep saver thread parent step values writes
          go (Just config) (step + 1) (config : stored)

-- | Return the delta history of one channel.
expectChannelHistory ::
  CheckpointSaver Text ->
  CheckpointConfig ->
  Text ->
  IO (DeltaChannelHistory Text)
expectChannelHistory saver config channel = do
  histories <- expectRight =<< saverDeltaHistory saver config [channel]
  case Map.lookup channel histories of
    Just history -> pure history
    Nothing ->
      expectationFailure
        ("expected a history entry for channel " <> Text.unpack channel)
        >> fail "unreachable after expectationFailure"

-- | Generate a fresh thread identifier.
freshThread :: IO ThreadId
freshThread = configThreadId <$> generateConfig Nothing Nothing Nothing

-- | The task identifier of a custom-chain step.
stepTaskId :: Int -> Text
stepTaskId step = Text.pack ("delta-step-" <> show step)

-- | A task identifier that sorts before every generated one.
taskIdSortsFirst :: Text
taskIdSortsFirst = "00000000-0000-0000-0000-000000000000"

-- | A task identifier that sorts after every generated one.
taskIdSortsLast :: Text
taskIdSortsLast = "ffffffff-ffff-ffff-ffff-ffffffffffff"

-- | The in-memory saver the tests use.
newTestSaver :: IO (CheckpointSaver Text)
newTestSaver =
  memoryCheckpointSaver <$> newMemorySaver checkpointSerdeConfig

-- | Unwrap a successful result or fail the test.
expectRight :: Show e => Either e a -> IO a
expectRight result =
  case result of
    Right value -> pure value
    Left failure ->
      expectationFailure ("expected a successful result, got " <> show failure)
        >> fail "unreachable after expectationFailure"
