-- | The SQLite saver registered with the checkpoint conformance suite.
module LangGraph.Checkpoint.Sqlite.ConformanceSpec (spec) where

import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (getCurrentTime)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

import LangGraph.Checkpoint.Base
  ( CheckpointSaver
  , checkpointSerdeConfig
  )
import LangGraph.Checkpoint.Conformance
  ( defaultValidateOptions
  , validate
  )
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
      ( CapCopyThread
      , CapDeleteForRuns
      , CapDeleteThread
      , CapDeltaChannelHistory
      , CapGetTuple
      , CapList
      , CapPrune
      , CapPut
      , CapPutWrites
      )
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest
  , checkpointerTest
  , declaring
  , withLifespan
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , conformanceLevel
  , renderReport
  )
import LangGraph.Checkpoint.Sqlite
  ( SqliteSaver
  , closeSqliteSaver
  , newSqliteSaver
  , sqliteCheckpointSaver
  )

-- | The conformance run registers the SQLite saver for its six implemented
-- capabilities and proves the report marks them all passed and at level
-- @FULL@ with 69 passing checks.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Sqlite conformance" $ do
  it "declares six capabilities, passes 69 checks and reports FULL for SqliteSaver" $ do
    databases <- newIORef []
    let registration = sqliteRegistration databases
    report <- validate registration defaultValidateOptions
    reportSaverName report `shouldBe` "SqliteSaver"
    conformanceLevel report `shouldBe` "FULL"
    let results = reportResults report
        declared =
          [ CapPut
          , CapPutWrites
          , CapGetTuple
          , CapList
          , CapDeleteThread
          , CapDeltaChannelHistory
          ]
    mapM_ (expectPassed results) declared
    length (filter resultDetected (Map.elems results)) `shouldBe` 6
    sum (map resultTestsPassed (Map.elems results)) `shouldBe` 69
    sum (map resultTestsFailed (Map.elems results)) `shouldBe` 0
    mapM_
      (expectNotDetected results)
      [CapDeleteForRuns, CapCopyThread, CapPrune]
    created <- readIORef databases
    length created `shouldBe` 6
    length (nub (map fst created)) `shouldBe` 6
    mapM_
      (\(path, _saver) -> do
        exists <- doesFileExist path
        exists `shouldBe` False)
      created

  it "runs the registration and fails with the report text when a check fails" $ do
    databases <- newIORef []
    report <- validate (sqliteRegistration databases) defaultValidateOptions
    expectNoFailures report
    conformanceLevel report `shouldBe` "FULL"

-- | Fail with the full rendered report when any check of the run failed, so a
-- regression is diagnosed from the report text rather than a bare boolean.
expectNoFailures :: CapabilityReport -> IO ()
expectNoFailures report =
  case concatMap resultFailures (Map.elems (reportResults report)) of
    [] -> pure ()
    _ -> expectationFailure (Text.unpack (renderReport report))

-- | The registration of the SQLite saver. Each capability group asks for a
-- fresh temporary database, and the lifespan removes every database file the
-- groups created.
sqliteRegistration ::
  IORef [(FilePath, SqliteSaver)] ->
  CheckpointerTest (CheckpointSaver Text)
sqliteRegistration databases =
  withLifespan (pure (removeDatabases databases)) $
    declaring
      [ CapPut
      , CapPutWrites
      , CapGetTuple
      , CapList
      , CapDeleteThread
      , CapDeltaChannelHistory
      ]
      (checkpointerTest "SqliteSaver" (newTempSaver databases))

-- | Open a fresh temporary database and expose it as a conformance saver,
-- remembering the handle so the lifespan can close and remove it.
newTempSaver ::
  IORef [(FilePath, SqliteSaver)] ->
  IO (CheckpointSaver Text)
newTempSaver databases = do
  entries <- readIORef databases
  path <- tempDbPath (length entries)
  saver <- newSqliteSaver checkpointSerdeConfig path
  modifyIORef' databases ((path, saver) :)
  pure (sqliteCheckpointSaver saver)

-- | Close every saver the groups created and remove its database file.
removeDatabases :: IORef [(FilePath, SqliteSaver)] -> IO ()
removeDatabases databases = do
  entries <- readIORef databases
  mapM_
    (\(path, saver) -> closeSqliteSaver saver >> removeDb path)
    entries

-- | Fail unless the capability was detected and every one of its checks
-- passed.
expectPassed ::
  Map.Map Capability CapabilityResult ->
  Capability ->
  IO ()
expectPassed results capability = do
  let result = results Map.! capability
  resultDetected result `shouldBe` True
  resultPassed result `shouldBe` Just True
  resultTestsFailed result `shouldBe` 0

-- | Fail unless the capability was left undetected and not passed.
expectNotDetected ::
  Map.Map Capability CapabilityResult ->
  Capability ->
  IO ()
expectNotDetected results capability = do
  let result = results Map.! capability
  resultDetected result `shouldBe` False
  resultPassed result `shouldBe` Nothing

-- | A unique database file path in the temporary directory, so the capability
-- groups never share one file.
tempDbPath :: Int -> IO FilePath
tempDbPath index = do
  now <- getCurrentTime
  dir <- getTemporaryDirectory
  pure $
    dir
      </> ( "a2a-langgraph-checkpoint-sqlite-conformance-"
              <> show index
              <> "-"
              <> show now
              <> ".db"
          )

-- | Remove the database and its write-ahead-logging siblings.
removeDb :: FilePath -> IO ()
removeDb path =
  mapM_ removeIfExists [path, path <> "-wal", path <> "-shm"]
  where
    removeIfExists file = do
      exists <- doesFileExist file
      when exists (removeFile file)
