module LangGraph.Checkpoint.Conformance.Spec.DeleteForRunsSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , MetadataValue (..)
  , SaverError
  , ThreadId
  , checkpointSerdeConfig
  , saverDeleteForRuns
  , saverGetTuple
  , saverList
  , saverPut
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeleteForRuns)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.DeleteForRuns
  ( deleteForRunsChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
  , generateMetadata
  )
import LangGraph.Checkpoint.Id (newCheckpointId)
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
  , shouldContain
  , shouldNotContain
  )

-- | The @delete_for_runs@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "delete_for_runs" $ do
  it "Only the named run is removed" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    run1 <- newRunId
    run2 <- newRunId
    first <- putWithRunId saver thread run1 Nothing Nothing
    _ <- putWithRunId saver thread run2 Nothing (Just first)
    before <- runIds saver thread Nothing
    before `shouldContain` [run1]
    before `shouldContain` [run2]
    _ <- expectRight =<< saverDeleteForRuns saver [run1]
    after <- runIds saver thread Nothing
    after `shouldNotContain` [run1]
    after `shouldContain` [run2]

  it "removes several runs together" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    run1 <- newRunId
    run2 <- newRunId
    run3 <- newRunId
    first <- putWithRunId saver thread run1 Nothing Nothing
    second <- putWithRunId saver thread run2 Nothing (Just first)
    _ <- putWithRunId saver thread run3 Nothing (Just second)
    before <- runIds saver thread Nothing
    before `shouldContain` [run1]
    before `shouldContain` [run2]
    before `shouldContain` [run3]
    _ <- expectRight =<< saverDeleteForRuns saver [run1, run2]
    after <- runIds saver thread Nothing
    after `shouldNotContain` [run1]
    after `shouldNotContain` [run2]
    after `shouldContain` [run3]

  it "keeps an unrelated run" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    keptRun <- newRunId
    deletedRun <- newRunId
    _ <- putWithRunId saver thread keptRun Nothing Nothing
    _ <- putWithRunId saver thread deletedRun Nothing Nothing
    _ <- expectRight =<< saverDeleteForRuns saver [deletedRun]
    after <- runIds saver thread Nothing
    after `shouldContain` [keptRun]

  it "removes the removed run's pending writes" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    runId <- newRunId
    stored <- putWithRunId saver thread runId Nothing Nothing
    _ <-
      expectRight
        =<< saverPutWrites saver stored [("ch", "val")] "task-delete-for-runs" ""
    before <- expectTuple =<< saverGetTuple saver stored
    length (maybe [] id (tuplePendingWrites before)) `shouldBe` 1
    _ <- expectRight =<< saverDeleteForRuns saver [runId]
    after <- expectRight =<< saverGetTuple saver stored
    after `shouldBe` Nothing

  it "An empty run list is a no-operation" $ do
    saver <- newTestSaver
    result <- saverDeleteForRuns saver []
    result `shouldBe` Right ()

  it "deletes an unknown run without an error" $ do
    saver <- newTestSaver
    unknown <- newRunId
    result <- saverDeleteForRuns saver [unknown]
    result `shouldBe` Right ()

  it "A run is removed in both namespaces" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
        rootNamespace = CheckpointNamespace ""
        childNamespace = CheckpointNamespace "child:1"
    runId <- newRunId
    _ <- putWithRunId saver thread runId (Just rootNamespace) Nothing
    _ <- putWithRunId saver thread runId (Just childNamespace) Nothing
    beforeRoot <- runIds saver thread Nothing
    beforeChild <- runIds saver thread (Just childNamespace)
    beforeRoot `shouldContain` [runId]
    beforeChild `shouldContain` [runId]
    _ <- expectRight =<< saverDeleteForRuns saver [runId]
    afterRoot <- runIds saver thread Nothing
    afterChild <- runIds saver thread (Just childNamespace)
    afterRoot `shouldNotContain` [runId]
    afterChild `shouldNotContain` [runId]

  it "holds 7 delete_for_runs checks and the in-memory saver passes all of them" $ do
    let checks = deleteForRunsChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 7
    length (nub (map checkName checks)) `shouldBe` 7
    map checkCapability checks `shouldBe` replicate 7 CapDeleteForRuns
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 7 Nothing

-- | Store a checkpoint whose metadata names a run identifier.
putWithRunId ::
  CheckpointSaver Text ->
  ThreadId ->
  Text ->
  Maybe CheckpointNamespace ->
  Maybe CheckpointConfig ->
  IO CheckpointConfig
putWithRunId saver thread runId namespace parent = do
  config <-
    generateConfig (Just thread) namespace (parent >>= configCheckpoint)
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  let metadata = generateMetadata (Map.singleton "run_id" (MetaText runId))
  expectRight
    =<< saverPut saver config checkpoint metadata Map.empty

-- | The run identifiers stored on a thread and namespace.
runIds ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  IO [Text]
runIds saver thread namespace = do
  config <- generateConfig (Just thread) namespace Nothing
  tuples <-
    expectRight
      =<< saverList saver (Just config) Map.empty Nothing Nothing
  pure (mapMaybe (metadataRunId . tupleMetadata) tuples)

-- | Generate a fresh run identifier.
newRunId :: IO Text
newRunId = do
  CheckpointId identifier <- newCheckpointId Nothing
  pure identifier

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
