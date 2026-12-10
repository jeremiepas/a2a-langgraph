-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The exporter interface and the exporter tracer.
--
-- It is shaped after @langchain_core/tracers/langchain.py@ without the LangSmith
-- client: an 'Exporter' creates a run when it starts, updates it when it ends or
-- fails, and flushes pending work. The 'ExporterTracer' wires an exporter to the
-- hooks of a 'Tracer'. A disabled exporter receives nothing, a failing exporter
-- operation is reported to the log of the tracer and never aborts the traced
-- call, and the last completed root run is kept, without its children, as the
-- latest run view.
--
-- The LangSmith client and its hosted service are not part of this library: a
-- caller who wants LangSmith writes an 'Exporter' over a client of their own.
module LangChain.Core.Tracers.Exporter
  ( Exporter (..)
  , ExporterSettings (..)
  , defaultExporterSettings
  , ExporterTracer (..)
  , newExporterTracer
  , copyWithMetadataDefaults
  , mergeTags
  , mergeMetadata
  , waitForExporter
  , latestRun
  ) where

import Control.Exception
  ( SomeAsyncException (..)
  , SomeException (..)
  , displayException
  , fromException
  , throwIO
  , try
  )
import Data.Aeson (Value, toJSON)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (typeOf)
import Data.UUID (UUID)
import LangChain.Core.Tracers.Base
  ( Tracer
  , TracerHooks (..)
  , defaultTracerHooks
  , Tracer (..)
  , newTracerWith
  )
import LangChain.Core.Tracers.Core (TracerCore, newTracerCore)
import LangChain.Core.Tracers.Schemas (Run (..), runMetadata)
import System.IO (hPutStrLn, stderr)

-- | The operations an exporter offers.
data Exporter = Exporter
  { exporterCreate :: Run -> IO ()
  -- ^ Called once when a run starts, with the run as it starts.
  , exporterUpdate :: Run -> IO ()
  -- ^ Called once when a run ends or fails, with its outputs or error and children.
  , exporterFlush :: IO ()
  -- ^ Wait for the pending work of the exporter.
  }

-- | The settings of an exporter tracer.
data ExporterSettings = ExporterSettings
  { exporterName :: !Text
  -- ^ The name of the tracer, also the name of its callback handler.
  , exporterEnabled :: !Bool
  -- ^ A disabled exporter receives no create and no update.
  , exporterExampleId :: !(Maybe UUID)
  -- ^ The reference example identifier set on every root run.
  , exporterTags :: ![Text]
  -- ^ The tags of the exporter.
  , exporterMetadata :: !(Map Text Value)
  -- ^ The metadata defaults of the exporter.
  , exporterLog :: Text -> IO ()
  -- ^ The log of the tracer, which receives the failures of the exporter.
  }

-- | Enabled settings named @exporter@, with no example, tag or metadata, whose
-- log writes to standard error.
defaultExporterSettings :: ExporterSettings
defaultExporterSettings =
  ExporterSettings
    { exporterName = "exporter"
    , exporterEnabled = True
    , exporterExampleId = Nothing
    , exporterTags = []
    , exporterMetadata = Map.empty
    , exporterLog = hPutStrLn stderr . Text.unpack
    }

-- | A tracer that forwards its runs to an exporter.
data ExporterTracer = ExporterTracer
  { exporterTracer :: !Tracer
  -- ^ The tracer to add to a callback configuration.
  , exporterSettings :: !ExporterSettings
  -- ^ The settings the tracer was built with.
  , exporterBackend :: !Exporter
  -- ^ The exporter that receives the runs.
  , exporterLatest :: !(IORef (Maybe Run))
  -- ^ The last completed root run, without its children.
  , exporterLogged :: !(IORef (Set (Text, Text)))
  -- ^ The operation and exception type pairs already logged.
  }

-- | Build an exporter tracer.
--
-- Create is called on every run start and update on every run end or error,
-- unless the exporter is disabled. The root run carries the reference example
-- identifier of the settings. A failure of an exporter operation is logged once
-- per operation and exception type and does not abort the traced call.
newExporterTracer :: ExporterSettings -> Exporter -> IO ExporterTracer
newExporterTracer settings backend = do
  core <- newTracerCore
  buildExporterTracer settings backend core

-- | Copy an exporter tracer with new metadata defaults.
--
-- The copy keeps the earlier value of every metadata key except @ls_agent_type@,
-- whose new value wins. It shares the run map and the order map of the source
-- (the 'TracerCore'), has its own latest run view and log-once set, and leaves
-- the source and its settings unchanged.
copyWithMetadataDefaults :: ExporterTracer -> Map Text Value -> IO ExporterTracer
copyWithMetadataDefaults source defaults =
  buildExporterTracer settings (exporterBackend source) (tracerCore (exporterTracer source))
  where
    old = exporterSettings source
    settings = old {exporterMetadata = mergeMetadata (exporterMetadata old) defaults}

-- | The sorted union of the tags of a run and the tags of an exporter, without
-- duplicates.
mergeTags :: [Text] -> [Text] -> [Text]
mergeTags runTagList exporterTagList = Set.toAscList (Set.fromList (runTagList <> exporterTagList))

-- | Complete the metadata of a run with the entries of the exporter whose key
-- the run does not hold. The run's own value wins, except for @ls_agent_type@,
-- whose exporter value always wins.
mergeMetadata :: Map Text Value -> Map Text Value -> Map Text Value
mergeMetadata runMeta exporterMeta =
  Map.union (Map.restrictKeys exporterMeta agentKey) (Map.union runMeta exporterMeta)
  where
    agentKey = Set.singleton "ls_agent_type"

-- | Apply 'mergeTags' and 'mergeMetadata' with the settings to a run.
applyDefaults :: ExporterSettings -> Run -> Run
applyDefaults settings run =
  run
    { runTags = mergeTags (runTags run) (exporterTags settings)
    , runExtra =
        if Map.null merged then runExtra run else Map.insert "metadata" (toJSON merged) (runExtra run)
    }
  where
    merged = mergeMetadata (runMetadata run) (exporterMetadata settings)

buildExporterTracer :: ExporterSettings -> Exporter -> TracerCore -> IO ExporterTracer
buildExporterTracer settings backend core = do
  latest <- newIORef Nothing
  logged <- newIORef Set.empty
  let guarded operation action run
        | exporterEnabled settings = do
            outcome <- try (action backend (applyDefaults settings (withExample run)))
            case outcome of
              Right () -> pure ()
              Left failure
                | Just (SomeAsyncException _) <- fromException failure -> throwIO failure
                | otherwise -> report operation failure
        | otherwise = pure ()
      withExample run = case runParentId run of
        Nothing -> run {runReferenceExampleId = exporterExampleId settings}
        Just _ -> run
      report operation failure@(SomeException exception) = do
        let key = (operation, Text.pack (show (typeOf exception)))
        fresh <- atomicModifyIORef' logged (\seen -> (Set.insert key seen, not (Set.member key seen)))
        if fresh
          then
            exporterLog settings $
              "Failed to " <> operation <> " run: " <> Text.pack (displayException failure)
          else pure ()
      hooks =
        (defaultTracerHooks (\run -> writeIORef latest (Just run {runChildRuns = []})))
          { onRunCreate = guarded "create" exporterCreate
          , onRunUpdate = guarded "update" exporterUpdate
          }
  let tracer = newTracerWith (exporterName settings) core hooks
  pure (ExporterTracer tracer settings backend latest logged)

-- | Wait for the pending work of the exporter.
waitForExporter :: ExporterTracer -> IO ()
waitForExporter = exporterFlush . exporterBackend

-- | The last completed root run, without its children.
latestRun :: ExporterTracer -> IO (Maybe Run)
latestRun = readIORef . exporterLatest
