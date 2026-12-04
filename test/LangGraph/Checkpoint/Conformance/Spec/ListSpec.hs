module LangGraph.Checkpoint.Conformance.Spec.ListSpec (spec) where

import Data.List (nub)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import LangGraph.Checkpoint.Base
  ( Checkpoint (..)
  , CheckpointConfig (..)
  , CheckpointMetadata (..)
  , CheckpointSaver
  , CheckpointSource (..)
  , CheckpointTuple (..)
  , MetadataValue (..)
  , ThreadId (..)
  , checkpointSerdeConfig
  , saverList
  , saverPut
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (CapList)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.List
  ( listChecks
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

-- | The @list@ checks and the behavior of the scenarios they pin.
spec :: Spec
spec = describe "list" $ do
  it "Four checkpoints are listed newest first" $ do
    saver <- newTestSaver
    let thread = ThreadId "list-ordering"
    configs <- storeListThread saver thread
    listConfig <- generateConfig (Just thread) Nothing Nothing
    tuples <-
      expectRight
        =<< saverList saver (Just listConfig) Map.empty Nothing Nothing
    map (checkpointId . tupleCheckpoint) tuples
      `shouldBe` reverse (mapMaybe configCheckpoint configs)

  it "The source filter keeps two checkpoints" $ do
    saver <- newTestSaver
    let thread = ThreadId "list-source"
    _ <- storeListThread saver thread
    listConfig <- generateConfig (Just thread) Nothing Nothing
    tuples <-
      expectRight
        =<< saverList
          saver
          (Just listConfig)
          (Map.singleton "source" (MetaText "input"))
          Nothing
          Nothing
    map (metadataStep . tupleMetadata) tuples `shouldBe` [Just 2, Just 0]
    map (metadataSource . tupleMetadata) tuples
      `shouldBe` [Just SourceInput, Just SourceInput]

  it "A cursor and a limit page through the thread" $ do
    saver <- newTestSaver
    let thread = ThreadId "list-cursor"
    configs <- storeListThread saver thread
    let ids = mapMaybe configCheckpoint configs
    before <- generateConfig (Just thread) Nothing (Just (ids !! 3))
    listConfig <- generateConfig (Just thread) Nothing Nothing
    tuples <-
      expectRight
        =<< saverList
          saver
          (Just listConfig)
          Map.empty
          (Just before)
          (Just 1)
    map (checkpointId . tupleCheckpoint) tuples `shouldBe` [ids !! 2]

  it "Two metadata keys must both match" $ do
    saver <- newTestSaver
    let thread = ThreadId "list-two-keys"
    _ <- storeWith saver thread SourceInput 1
    _ <- storeWith saver thread SourceLoop 1
    _ <- storeWith saver thread SourceInput 2
    listConfig <- generateConfig (Just thread) Nothing Nothing
    tuples <-
      expectRight
        =<< saverList
          saver
          (Just listConfig)
          ( Map.fromList
              [ ("source", MetaText "input")
              , ("step", MetaInt 2)
              ]
          )
          Nothing
          Nothing
    map (metadataSource . tupleMetadata) tuples `shouldBe` [Just SourceInput]
    map (metadataStep . tupleMetadata) tuples `shouldBe` [Just 2]

  it "holds 16 list checks and the in-memory saver passes all of them" $ do
    let checks = listChecks :: [Check (CheckpointSaver Text)]
    length checks `shouldBe` 16
    length (nub (map checkName checks)) `shouldBe` 16
    map checkCapability checks `shouldBe` replicate 16 CapList
    saver <- newTestSaver
    results <- mapM (runCheck saver) checks
    results `shouldBe` replicate 16 Nothing

-- | Store four chained checkpoints with alternating source and increasing step.
storeListThread ::
  CheckpointSaver Text -> ThreadId -> IO [CheckpointConfig]
storeListThread saver thread = go Nothing 0 []
  where
    go parent step stored
      | step >= 4 = pure (reverse stored)
      | otherwise = do
          let source = if even step then SourceInput else SourceLoop
          storedConfig <- storeWithParent saver thread parent source step
          go (Just storedConfig) (step + 1) (storedConfig : stored)

-- | Store one checkpoint in the root namespace of the thread.
storeWith ::
  CheckpointSaver Text ->
  ThreadId ->
  CheckpointSource ->
  Int ->
  IO CheckpointConfig
storeWith saver thread source step =
  storeWithParent saver thread Nothing source step

-- | Store one checkpoint, optionally naming a parent.
storeWithParent ::
  CheckpointSaver Text ->
  ThreadId ->
  Maybe CheckpointConfig ->
  CheckpointSource ->
  Int ->
  IO CheckpointConfig
storeWithParent saver thread parent source step = do
  config <-
    generateConfig (Just thread) Nothing (parent >>= configCheckpoint)
  checkpoint <- generateCheckpoint Nothing Nothing Nothing Nothing
  let metadata =
        (generateMetadata Map.empty)
          { metadataSource = Just source
          , metadataStep = Just step
          }
  expectRight
    =<< saverPut saver config checkpoint metadata Map.empty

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
