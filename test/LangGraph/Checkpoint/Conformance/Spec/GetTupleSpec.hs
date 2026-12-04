module LangGraph.Checkpoint.Conformance.Spec.GetTupleSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointMetadata (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , PendingWrite (..)
  , SaverError
  , ThreadId (..)
  , checkpointSerdeConfig
  , saverGetTuple
  , saverPut
  , saverPutWrites
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapGetTuple)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.GetTuple
  ( getTupleChecks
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

-- | The @get_tuple@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "get_tuple" $ do
  it "The newest checkpoint is returned without an identifier" $ do
    saver <- newTestSaver
    let thread = ThreadId "get-tuple-latest"
    configs <- storeChain saver thread 3
    latest <- generateConfig (Just thread) Nothing Nothing
    tuple <- expectTuple =<< saverGetTuple saver latest
    configCheckpoint (tupleConfig tuple)
      `shouldBe` configCheckpoint (last configs)
    metadataStep (tupleMetadata tuple) `shouldBe` Just 2

  it "A missing checkpoint identifier returns no tuple" $ do
    saver <- newTestSaver
    stored <- storeFresh saver
    missing <-
      generateConfig
        (Just (configThreadId stored))
        (configNamespace stored)
        (Just (CheckpointId "missing"))
    maybeTuple <- expectRight =<< saverGetTuple saver missing
    maybeTuple `shouldBe` Nothing

  it "returns the parent link only for the checkpoint written with a parent" $ do
    saver <- newTestSaver
    let thread = ThreadId "get-tuple-parent"
    configs <- storeChain saver thread 2
    first <- expectTuple =<< saverGetTuple saver (configs !! 0)
    second <- expectTuple =<< saverGetTuple saver (configs !! 1)
    tupleParentConfig first `shouldBe` Nothing
    (tupleParentConfig second >>= configCheckpoint)
      `shouldBe` configCheckpoint (configs !! 0)

  it "Pending writes are ordered by task path" $ do
    saver <- newTestSaver
    stored <- storeFresh saver
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stored
          [("ch", "b")]
          "00000000-0000-0000-0000-000000000000"
          "~pull, 02"
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stored
          [("ch", "a1"), ("ch", "a2")]
          "ffffffff-ffff-ffff-ffff-ffffffffffff"
          "~pull, 01"
    _ <-
      expectRight
        =<< saverPutWrites
          saver
          stored
          [("ch", "input")]
          "88888888-8888-8888-8888-888888888888"
          ""
    tuple <- expectTuple =<< saverGetTuple saver stored
    map pendingValue (maybe [] id (tuplePendingWrites tuple))
      `shouldBe` ["input", "a1", "a2", "b"]

  it "holds 11 get_tuple checks and the in-memory saver passes all of them" $ do
    let checks = getTupleChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 11
    length (nub (map checkName checks)) `shouldBe` 11
    map checkCapability checks `shouldBe` replicate 11 CapGetTuple
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 11 Nothing

-- | Store a checkpoint in the root namespace of a fresh thread.
storeFresh :: CheckpointSaver Text -> IO CheckpointConfig
storeFresh saver = do
  config <- generateConfig Nothing Nothing Nothing
  storeAt saver config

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
