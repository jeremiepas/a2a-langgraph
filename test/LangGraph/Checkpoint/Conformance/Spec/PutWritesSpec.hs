module LangGraph.Checkpoint.Conformance.Spec.PutWritesSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId
  , checkpointSerdeConfig
  , saverGetTuple
  , saverPut
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPutWrites)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.PutWrites
  ( putWritesChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
  , generateMetadata
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue (valueRecord)
  )
import LangGraph.Checkpoint.Memory
  ( memoryCheckpointSaver
  , newMemorySaver
  )
import LangGraph.Checkpoint.Serde.Types
  ( errorChannel
  , interruptChannel
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The @put_writes@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "put_writes" $ do
  it "does not duplicate a repeated write" $ do
    saver <- newTestSaver
    let taskId = "task-idempotent"
    stored <- storeFresh saver
    _ <- expectRight =<< saverPutWrites saver stored [("ch", "val")] taskId ""
    _ <- expectRight =<< saverPutWrites saver stored [("ch", "val")] taskId ""
    tuple <- expectTuple =<< saverGetTuple saver stored
    let writes = pendingWrites tuple
    length writes `shouldBe` 1
    map pendingTaskId writes `shouldBe` [taskId]
    map pendingChannel writes `shouldBe` ["ch"]
    map pendingValue writes `shouldBe` ["val"]

  it "preserves the __error__ and __interrupt__ values" $ do
    saver <- newTestSaver
    let taskId = "task-special"
        errorValue = "something went wrong" :: Text
        interruptValue = valueRecord [("reason", 1)] :: Text
    stored <- storeFresh saver
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stored
          [(errorChannel, errorValue), (interruptChannel, interruptValue)]
          taskId
          ""
    tuple <- expectTuple =<< saverGetTuple saver stored
    let writes = pendingWrites tuple
        errorWrites =
          [ write
          | write <- writes
          , pendingTaskId write == taskId
          , pendingChannel write == errorChannel
          ]
        interruptWrites =
          [ write
          | write <- writes
          , pendingTaskId write == taskId
          , pendingChannel write == interruptChannel
          ]
    map pendingValue errorWrites `shouldBe` [errorValue]
    map pendingValue interruptWrites `shouldBe` [interruptValue]

  it "keeps the root and child namespace writes isolated" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
        rootNamespace = CheckpointNamespace ""
        childNamespace = CheckpointNamespace "child:1"
    root <- storeInNamespace saver thread rootNamespace
    child <- storeInNamespace saver thread childNamespace
    _ <-
      expectRight
        =<< saverPutWrites saver root [("ch", "root_val")] "task-root" ""
    _ <-
      expectRight
        =<< saverPutWrites saver child [("ch", "child_val")] "task-child" ""
    rootTuple <- expectTuple =<< saverGetTuple saver root
    childTuple <- expectTuple =<< saverGetTuple saver child
    map pendingValue (pendingWrites rootTuple) `shouldBe` ["root_val"]
    map pendingValue (pendingWrites childTuple) `shouldBe` ["child_val"]

  it "starts a new checkpoint with no pending writes" $ do
    saver <- newTestSaver
    first <- storeFresh saver
    _ <- expectRight =<< saverPutWrites saver first [("ch", "old_write")] "task-old" ""
    secondConfig <-
      generateConfig
        (Just (configThreadId first))
        (configNamespace first)
        (configCheckpoint first)
    second <- storeFreshAt saver secondConfig
    tuple <- expectTuple =<< saverGetTuple saver second
    pendingWrites tuple `shouldBe` []

  it "holds 10 put_writes checks and the in-memory saver passes all of them" $ do
    let checks = putWritesChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 10
    length (nub (map checkName checks)) `shouldBe` 10
    map checkCapability checks `shouldBe` replicate 10 CapPutWrites
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 10 Nothing

-- | Store a checkpoint in the root namespace of a fresh thread.
storeFresh :: CheckpointSaver Text -> IO CheckpointConfig
storeFresh saver = do
  config <- generateConfig Nothing Nothing Nothing
  storeFreshAt saver config

-- | Store a checkpoint in the given configuration.
storeFreshAt :: CheckpointSaver Text -> CheckpointConfig -> IO CheckpointConfig
storeFreshAt saver config = do
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  expectRight
    =<< saverPut
      saver
      config
      checkpoint
      (generateMetadata Map.empty)
      Map.empty

-- | Store a checkpoint in one namespace of a thread.
storeInNamespace ::
  CheckpointSaver Text ->
  ThreadId ->
  CheckpointNamespace ->
  IO CheckpointConfig
storeInNamespace saver thread namespace = do
  config <- generateConfig (Just thread) (Just namespace) Nothing
  storeFreshAt saver config

-- | The pending writes of a tuple, treating an absent list as empty.
pendingWrites :: CheckpointTuple v -> [PendingWrite v]
pendingWrites tuple = maybe [] id (tuplePendingWrites tuple)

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

-- | Unwrap a successful checkpoint tuple or fail the test.
expectTuple ::
  Either SaverError (Maybe (CheckpointTuple v)) ->
  IO (CheckpointTuple v)
expectTuple result = do
  maybeTuple <- expectRight result
  case maybeTuple of
    Just tuple -> pure tuple
    Nothing ->
      expectationFailure "expected a checkpoint tuple, got no tuple"
        >> fail "unreachable after expectationFailure"
