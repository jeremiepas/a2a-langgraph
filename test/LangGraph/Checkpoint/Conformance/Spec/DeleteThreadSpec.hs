module LangGraph.Checkpoint.Conformance.Spec.DeleteThreadSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointNamespace (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , SaverError
  , ThreadId
  , checkpointSerdeConfig
  , saverDeleteThread
  , saverGetTuple
  , saverPut
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapDeleteThread)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.DeleteThread
  ( deleteThreadChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
  , generateMetadata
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

-- | The @delete_thread@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "delete_thread" $ do
  it "Both namespaces of a thread are removed" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
        childNamespace = CheckpointNamespace "child:1"
    _ <- storeChain saver thread 3
    _ <-
      storeAt
        saver
        =<< generateConfig (Just thread) (Just childNamespace) Nothing
    other <- generateConfig Nothing Nothing Nothing
    otherStored <- storeAt saver other
    _ <- expectRight =<< saverDeleteThread saver thread
    rootConfig <- generateConfig (Just thread) Nothing Nothing
    childConfig <-
      generateConfig (Just thread) (Just childNamespace) Nothing
    root <- expectRight =<< saverGetTuple saver rootConfig
    child <- expectRight =<< saverGetTuple saver childConfig
    remaining <- expectTuple =<< saverGetTuple saver other
    root `shouldBe` Nothing
    child `shouldBe` Nothing
    configCheckpoint (tupleConfig remaining)
      `shouldBe` configCheckpoint otherStored

  it "Deleting a thread removes its write" $ do
    saver <- newTestSaver
    seed <- generateConfig Nothing Nothing Nothing
    let thread = configThreadId seed
    stored <- storeAt saver seed
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stored
          [("ch", "val")]
          "task-delete-thread"
          ""
    before <- expectTuple =<< saverGetTuple saver stored
    length (maybe [] id (tuplePendingWrites before)) `shouldBe` 1
    _ <- expectRight =<< saverDeleteThread saver thread
    after <- expectRight =<< saverGetTuple saver stored
    after `shouldBe` Nothing

  it "leaves another thread untouched" $ do
    saver <- newTestSaver
    firstSeed <- generateConfig Nothing Nothing Nothing
    secondSeed <- generateConfig Nothing Nothing Nothing
    _ <- storeAt saver firstSeed
    secondStored <- storeAt saver secondSeed
    _ <- expectRight =<< saverDeleteThread saver (configThreadId firstSeed)
    firstAfter <- expectRight =<< saverGetTuple saver firstSeed
    secondAfter <- expectTuple =<< saverGetTuple saver secondSeed
    firstAfter `shouldBe` Nothing
    configCheckpoint (tupleConfig secondAfter)
      `shouldBe` configCheckpoint secondStored

  it "Deleting an unknown thread does nothing" $ do
    saver <- newTestSaver
    unknown <- generateConfig Nothing Nothing Nothing
    result <- saverDeleteThread saver (configThreadId unknown)
    result `shouldBe` Right ()
    after <- expectRight =<< saverGetTuple saver unknown
    after `shouldBe` Nothing

  it "holds 5 delete_thread checks and the in-memory saver passes all of them" $ do
    let checks = deleteThreadChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 5
    length (nub (map checkName checks)) `shouldBe` 5
    map checkCapability checks `shouldBe` replicate 5 CapDeleteThread
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 5 Nothing

-- | Store a checkpoint in the given configuration.
storeAt :: CheckpointSaver Text -> CheckpointConfig -> IO CheckpointConfig
storeAt saver config = do
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  expectRight
    =<< saverPut
      saver
      config
      checkpoint
      (generateMetadata Map.empty)
      Map.empty

-- | Store a chain of checkpoints on one thread, each naming its predecessor.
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
          config <-
            generateConfig
              (Just thread)
              Nothing
              (parent >>= configCheckpoint)
          checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
          storedConfig <-
            expectRight
              =<< saverPut
                saver
                config
                checkpoint
                ((generateMetadata Map.empty) {metadataStep = Just step})
                Map.empty
          go (Just storedConfig) (step + 1) (storedConfig : stored)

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
