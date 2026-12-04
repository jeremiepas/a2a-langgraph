module LangGraph.Checkpoint.Conformance.Spec.PutSpec (spec) where

import Data.List (nub)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( ChannelVersion (VersionInt)
  , Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointId (..)
  , CheckpointSaver
  , CheckpointTuple (..)
  , SaverError
  , ThreadId (..)
  , checkpointSerdeConfig
  , saverGetTuple
  , saverPut
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapPut)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.Put
  ( putChecks
  )
import LangGraph.Checkpoint.Conformance.TestUtils
  ( generateCheckpoint
  , generateConfig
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

-- | The @put@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "put" $ do
  it "round-trips the identifier, channel value and channel version" $ do
    saver <- newTestSaver
    config <- generateConfig Nothing Nothing Nothing
    checkpoint <-
      generateCheckpoint
        (Just (CheckpointId "cp1"))
        (Just (Map.singleton "msg" "hello"))
        (Just (Map.singleton "msg" (VersionInt 1)))
        Nothing
    stored <-
      expectRight
        =<< saverPut
          saver
          config
          checkpoint
          (generateMetadata Map.empty)
          (Map.singleton "msg" (VersionInt 1))
    tuple <- expectTuple =<< saverGetTuple saver stored
    configCheckpoint (tupleConfig tuple)
      `shouldBe` Just (CheckpointId "cp1")
    Map.lookup "msg" (checkpointValues (tupleCheckpoint tuple))
      `shouldBe` Just "hello"
    Map.lookup "msg" (checkpointChannelVersions (tupleCheckpoint tuple))
      `shouldBe` Just (VersionInt 1)

  it "rebuilds the unchanged channel from its prior version" $ do
    saver <- newTestSaver
    let thread = ThreadId "put-incremental"
        values1 =
          Map.fromList [("a", "v1"), ("b", "v2")] :: Map Text Text
        versions1 =
          Map.fromList [("a", VersionInt 1), ("b", VersionInt 1)]
        values2 =
          Map.fromList [("a", "v1_updated"), ("b", "v2")] :: Map Text Text
        versions2 =
          Map.fromList [("a", VersionInt 2), ("b", VersionInt 1)]
    stored1 <-
      expectRight
        =<< putTestCheckpoint
          saver
          (Just thread)
          Nothing
          Nothing
          (Just values1)
          (Just versions1)
          Nothing
          (Just versions1)
    stored2 <-
      expectRight
        =<< putTestCheckpoint
          saver
          (Just thread)
          Nothing
          (Just stored1)
          (Just values2)
          (Just versions2)
          Nothing
          (Just (Map.singleton "a" (VersionInt 2)))
    tuple2 <- expectTuple =<< saverGetTuple saver stored2
    tuple1 <- expectTuple =<< saverGetTuple saver stored1
    Map.lookup "a" (checkpointValues (tupleCheckpoint tuple2))
      `shouldBe` Just "v1_updated"
    Map.lookup "b" (checkpointValues (tupleCheckpoint tuple2))
      `shouldBe` Just "v2"
    Map.lookup "a" (checkpointValues (tupleCheckpoint tuple1))
      `shouldBe` Just "v1"

  it "omits a dropped channel from the loaded values" $ do
    saver <- newTestSaver
    let thread = ThreadId "put-channel-removed"
        values1 =
          Map.fromList [("a", "v1"), ("b", "v2")] :: Map Text Text
        versions1 =
          Map.fromList [("a", VersionInt 1), ("b", VersionInt 1)]
        values2 = Map.singleton "a" "v1_updated" :: Map Text Text
        versions2 = Map.singleton "a" (VersionInt 2)
    stored1 <-
      expectRight
        =<< putTestCheckpoint
          saver
          (Just thread)
          Nothing
          Nothing
          (Just values1)
          (Just versions1)
          Nothing
          (Just versions1)
    stored2 <-
      expectRight
        =<< putTestCheckpoint
          saver
          (Just thread)
          Nothing
          (Just stored1)
          (Just values2)
          (Just versions2)
          Nothing
          (Just versions2)
    tuple2 <- expectTuple =<< saverGetTuple saver stored2
    Map.lookup "a" (checkpointValues (tupleCheckpoint tuple2))
      `shouldBe` Just "v1_updated"
    Map.member "b" (checkpointValues (tupleCheckpoint tuple2))
      `shouldBe` False

  it "holds 17 put checks and the in-memory saver passes all of them" $ do
    let checks = putChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 17
    length (nub (map checkName checks)) `shouldBe` 17
    map checkCapability checks `shouldBe` replicate 17 CapPut
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 17 Nothing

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
