-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The SQLite store: its set-up, get, put and delete, its search and listing,
-- its time-to-live sweep and its vector search.
module LangGraph.Store.Sqlite
  ( sqliteSetup
  , storeMigrations
  , vectorMigrations
  ) where

import Control.Monad (forM_, when)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Database.SQLite.Simple
  ( Connection
  , Only (..)
  , Query (..)
  , execute
  , execute_
  , query_
  , withTransaction
  )
import LangGraph.Store.Base (IndexConfig)
import LangGraph.Store.Sqlite.Schema (storeMigrations, vectorMigrations)

-- | Create the store schema and apply the migrations that are not recorded yet.
--
-- The first call creates the @store_migrations@ table and applies the five
-- store migrations, which create the @store@ table, its two indexes and its
-- expiry columns. With an index configuration it also creates the
-- @vector_migrations@ table and applies the vector migration, which creates the
-- @store_vectors@ table with its cascade delete. A second call reads the
-- recorded versions and applies nothing.
sqliteSetup :: Connection -> Maybe IndexConfig -> IO ()
sqliteSetup connection indexConfiguration = do
  execute_ connection "PRAGMA foreign_keys = ON"
  runMigrations connection "store_migrations" storeMigrations
  case indexConfiguration of
    Nothing -> pure ()
    Just _ -> runMigrations connection "vector_migrations" vectorMigrations

-- | Apply the migrations of a version table whose version rows are missing.
--
-- The version table is created when it does not exist. Each statement is run
-- in order together with the insert of its version, in one transaction, so a
-- failure leaves neither the statement nor its version behind.
runMigrations :: Connection -> Text -> [Text] -> IO ()
runMigrations connection versionTable migrations = do
  execute_ connection createVersionTable
  withTransaction connection $ do
    applied <- query_ connection selectVersions :: IO [Only Int]
    let appliedVersions = Set.fromList (map fromOnly applied) :: Set Int
    forM_ (zip [0 ..] migrations) $ \(version, statement) ->
      when (Set.notMember version appliedVersions) $ do
        execute_ connection (Query statement)
        execute connection insertVersion (Only version)
  where
    createVersionTable =
      Query
        ( "CREATE TABLE IF NOT EXISTS "
            <> versionTable
            <> " (version INTEGER PRIMARY KEY)"
        )
    selectVersions =
      Query ("SELECT version FROM " <> versionTable <> " ORDER BY version")
    insertVersion =
      Query ("INSERT INTO " <> versionTable <> " (version) VALUES (?)")
