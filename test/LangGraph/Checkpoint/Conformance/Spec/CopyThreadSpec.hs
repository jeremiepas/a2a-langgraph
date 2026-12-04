module LangGraph.Checkpoint.Conformance.Spec.CopyThreadSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId
  , checkpointSerdeConfig
  , saverCopyThread
  , saverGetTuple
  , saverList
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapCopyThread)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.CopyThread
  ( copyThreadChecks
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

-- | The @copy_thread@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "copy_thread" $ do
  it "copies three checkpoints with their identifiers and order" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    targetSeed <- generateConfig Nothing Nothing Nothing
    let sourceThread = configThreadId seed
        targetThread = configThreadId targetSeed
    stored <- storeChain saver sourceThread 3
    before <- listAll saver sourceThread Nothing
    length before `shouldBe` 3
    _ <- expectRight =<< saverCopyThread saver sourceThread targetThread
    after <- listAll saver targetThread Nothing
    length after `shouldBe` 3
    map (configCheckpoint . tupleConfig) after
      `shouldBe` map (configCheckpoint . tupleConfig) before
    map (checkpointId . tupleCheckpoint) after
      `shouldBe` map (checkpointId . tupleCheckpoint) before
    map (checkpointValues . tupleCheckpoint) after
      `shouldBe` map (checkpointValues . tupleCheckpoint) before
    map (metadataStep . tupleMetadata) after
      `shouldBe` map (metadataStep . tupleMetadata) before
    length stored `shouldBe` 3
    sourceAfter <- listAll saver sourceThread Nothing
    map (configCheckpoint . tupleConfig) sourceAfter
      `shouldBe` map (configCheckpoint . tupleConfig) before

  it "copies one checkpoint per namespace" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    targetSeed <- generateConfig Nothing Nothing Nothing
    let sourceThread = configThreadId seed
        targetThread = configThreadId targetSeed
        rootNamespace = CheckpointNamespace ""
        childNamespace = CheckpointNamespace "child:1"
    rootStored <-
      storeOne saver sourceThread (Just rootNamespace) 0
    childStored <-
      storeOne saver sourceThread (Just childNamespace) 1
    _ <- expectRight =<< saverCopyThread saver sourceThread targetThread
    rootTuples <- listAll saver targetThread (Just rootNamespace)
    childTuples <- listAll saver targetThread (Just childNamespace)
    length rootTuples `shouldBe` 1
    length childTuples `shouldBe` 1
    map (configCheckpoint . tupleConfig) rootTuples
      `shouldBe` [configCheckpoint rootStored]
    map (configCheckpoint . tupleConfig) childTuples
      `shouldBe` [configCheckpoint childStored]

  it "copies the newest checkpoint's pending write" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    targetSeed <- generateConfig Nothing Nothing Nothing
    let sourceThread = configThreadId seed
        targetThread = configThreadId targetSeed
    stored <- storeChain saver sourceThread 3
    let newest = last stored
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          newest
          [("ch", "val")]
          "copy-thread-task"
          ""
    _ <- expectRight =<< saverCopyThread saver sourceThread targetThread
    targetLatest <- generateConfig (Just targetThread) Nothing Nothing
    tuple <- expectTuple =<< saverGetTuple saver targetLatest
    case maybe [] id (tuplePendingWrites tuple) of
      [write] -> do
        pendingTaskId write `shouldBe` "copy-thread-task"
        pendingChannel write `shouldBe` "ch"
        pendingValue write `shouldBe` "val"
      writes -> expectationFailure ("expected 1 pending write, got " <> show (length writes))

  it "holds 8 copy_thread checks and the in-memory saver passes all of them" $ do
    let checks = copyThreadChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 8
    length (nub (map checkName checks)) `shouldBe` 8
    map checkCapability checks `shouldBe` replicate 8 CapCopyThread
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 8 Nothing

-- | Store a chain of checkpoints and return their configurations, oldest first.
storeChain ::
  CheckpointSaver Text ->
  ThreadId ->
  Int ->
  IO [CheckpointConfig]
storeChain saver thread count =
  go Nothing 0 []
  where
    go parent step stored
      | step >= count = pure (reverse stored)
      | otherwise = do
          let values =
                Map.singleton
                  "ch"
                  ("value-" <> Text.pack (show step))
              versions = Map.singleton "ch" (VersionInt (step + 1))
              metadata =
                (generateMetadata Map.empty) {metadataStep = Just step}
          config <-
            expectRight
              =<< putTestCheckpoint
                saver
                (Just thread)
                Nothing
                parent
                (Just values)
                (Just versions)
                (Just metadata)
                (Just versions)
          go (Just config) (step + 1) (config : stored)

-- | Store one checkpoint at a namespace.
storeOne ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  Int ->
  IO CheckpointConfig
storeOne saver thread namespace step = do
  let values =
        Map.singleton
          "ch"
          ("value-" <> Text.pack (show step))
      versions = Map.singleton "ch" (VersionInt 1)
      metadata = (generateMetadata Map.empty) {metadataStep = Just step}
  expectRight
    =<< putTestCheckpoint
      saver
      (Just thread)
      namespace
      Nothing
      (Just values)
      (Just versions)
      (Just metadata)
      (Just versions)

-- | List every checkpoint of a thread, optionally filtered to a namespace.
listAll ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointNamespace ->
  IO [CheckpointTuple Text]
listAll saver thread namespace = do
  config <- generateConfig (Just thread) namespace Nothing
  expectRight =<< saverList saver (Just config) Map.empty Nothing Nothing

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
