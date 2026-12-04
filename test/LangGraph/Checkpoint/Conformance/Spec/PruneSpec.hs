module LangGraph.Checkpoint.Conformance.Spec.PruneSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , PendingWrite (..)
  , PruneStrategy (..)
  , SaverError
  , ThreadId
  , checkpointSerdeConfig
  , saverGetTuple
  , saverList
  , saverPrune
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPrune)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.Prune
  ( pruneChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateConfig
  , generateMetadata
  , putTestCheckpoint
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

-- | The @prune@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "prune" $ do
  it "keeps the newest checkpoint and its pending write" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    stored <- storeChain saver thread Nothing 4
    let newest = last stored
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          newest
          [("ch", "val")]
          "prune-write-task"
          ""
    _ <- expectRight =<< saverPrune saver [thread] KeepLatest
    after <- listAll saver thread Nothing
    length after `shouldBe` 1
    map (configCheckpoint . tupleConfig) after
      `shouldBe` [configCheckpoint newest]
    tuple <- expectTuple =<< saverGetTuple saver (rootConfig thread)
    case maybe [] id (tuplePendingWrites tuple) of
      [write] -> do
        pendingChannel write `shouldBe` "ch"
        pendingValue write `shouldBe` "val"
      writes ->
        expectationFailure
          ("expected 1 pending write, got " <> show (length writes))

  it "keeps the newest checkpoint per namespace" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
        rootNamespace = CheckpointNamespace ""
        childNamespace = CheckpointNamespace "child:1"
    rootStored <- storeChain saver thread (Just rootNamespace) 3
    childStored <- storeChain saver thread (Just childNamespace) 2
    _ <- expectRight =<< saverPrune saver [thread] KeepLatest
    rootTuples <- listAll saver thread (Just rootNamespace)
    childTuples <- listAll saver thread (Just childNamespace)
    length rootTuples `shouldBe` 1
    length childTuples `shouldBe` 1
    map (configCheckpoint . tupleConfig) rootTuples
      `shouldBe` [configCheckpoint (last rootStored)]
    map (configCheckpoint . tupleConfig) childTuples
      `shouldBe` [configCheckpoint (last childStored)]

  it "empties the thread with the delete strategy" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    _ <- storeChain saver thread Nothing 3
    _ <- expectRight =<< saverPrune saver [thread] DeleteAll
    after <- listAll saver thread Nothing
    after `shouldBe` []

  it "leaves an unlisted thread untouched" $ do
    saver <- newTestSaver
    firstSeed <- generateConfig Nothing Nothing Nothing
    secondSeed <- generateConfig Nothing Nothing Nothing
    let firstThread = configThreadId firstSeed
        secondThread = configThreadId secondSeed
    _ <- storeChain saver firstThread Nothing 3
    _ <- storeChain saver secondThread Nothing 2
    before <- listAll saver secondThread Nothing
    _ <- expectRight =<< saverPrune saver [firstThread] KeepLatest
    after <- listAll saver secondThread Nothing
    map (configCheckpoint . tupleConfig) after
      `shouldBe` map (configCheckpoint . tupleConfig) before

  it "holds 8 prune checks and the in-memory saver passes all of them" $ do
    let checks = pruneChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 8
    length (nub (map checkName checks)) `shouldBe` 8
    map checkCapability checks `shouldBe` replicate 8 CapPrune
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 8 Nothing

-- | Store a chain of checkpoints and return their configurations, oldest first.
storeChain ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  Int ->
  IO [CheckpointConfig]
storeChain saver thread namespace count =
  go Nothing 0 []
  where
    go parent step stored
      | step >= count = pure (reverse stored)
      | otherwise = do
          let metadata =
                (generateMetadata Map.empty) {metadataStep = Just step}
          config <-
            expectRight
              =<< putTestCheckpoint
                saver
                (Just thread)
                namespace
                parent
                Nothing
                Nothing
                (Just metadata)
                Nothing
          go (Just config) (step + 1) (config : stored)

-- | List every checkpoint of a thread, optionally filtered to a namespace.
listAll ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  IO [CheckpointTuple Text]
listAll saver thread namespace = do
  config <- generateConfig (Just thread) namespace Nothing
  expectRight =<< saverList saver (Just config) Map.empty Nothing Nothing

-- | A configuration for the root namespace of a thread.
rootConfig :: ThreadId -> CheckpointConfig
rootConfig thread =
  CheckpointConfig
    { configThreadId = thread
    , configNamespace = Nothing
    , configCheckpoint = Nothing
    , configMetadata = Map.empty
    , configExtra = Map.empty
    }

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
