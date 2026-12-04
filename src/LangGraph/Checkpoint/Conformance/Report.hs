-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | Reports of a conformance run and the progress of its checks.
module LangGraph.Checkpoint.Conformance.Report
  ( -- * Capability results
    CapabilityResult (..)

    -- * Reports
  , CapabilityReport (..)

    -- * Pass predicates
  , passedAllBase
  , passedAll

    -- * Conformance level
  , conformanceLevel

    -- * Rendering
  , renderReport
  , reportToJSON

    -- * Progress
  , Progress (..)
  , quietProgress
  , dotProgress
  , verboseProgress
  ) where

import Data.Aeson (Value, object, (.=))
import Data.List (sortOn)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
  , baseCapabilities
  , capabilityName
  , extendedCapabilities
  )

-- | The outcome of one capability group in a conformance run.
--
-- A skipped, unselected or undetected capability has 'resultPassed' @Nothing@
-- and is not counted as passing.
data CapabilityResult = CapabilityResult
  { -- | The capability this result describes.
    resultCapability :: Capability
  , -- | Whether the saver declared the capability and the run selected it.
    resultDetected :: Bool
  , -- | Whether the capability passed. Absent when the capability was skipped
    -- or not implemented.
    resultPassed :: Maybe Bool
  , -- | The number of checks that passed.
    resultTestsPassed :: Int
  , -- | The number of checks that failed.
    resultTestsFailed :: Int
  , -- | The number of checks that were skipped.
    resultTestsSkipped :: Int
  , -- | The messages of the failed checks.
    resultFailures :: [Text]
  }
  deriving stock (Eq, Show)

-- | The report of a conformance run: the saver's name and one result per
-- capability.
data CapabilityReport = CapabilityReport
  { -- | The name the saver is reported under.
    reportSaverName :: Text
  , -- | The result of each capability the run considered.
    reportResults :: Map Capability CapabilityResult
  }
  deriving stock (Eq, Show)

-- | Whether all five base capabilities passed.
--
-- A base capability that is absent, not detected or skipped is not passing,
-- so this is true exactly when each base capability has a result whose
-- 'resultPassed' is @Just True@.
passedAllBase :: CapabilityReport -> Bool
passedAllBase report =
  all basePassed (Set.toList baseCapabilities)
  where
    results = reportResults report
    basePassed capability =
      maybe False ((== Just True) . resultPassed) (Map.lookup capability results)

-- | Whether every detected capability passed.
--
-- Undetected, skipped and unselected capabilities are ignored. When no
-- capability is detected the predicate is vacuously true.
passedAll :: CapabilityReport -> Bool
passedAll report =
  all ((== Just True) . resultPassed) detected
  where
    detected =
      filter resultDetected (Map.elems (reportResults report))

-- | Whether at least one base capability passed.
anyBasePassed :: CapabilityReport -> Bool
anyBasePassed report =
  any basePassed (Set.toList baseCapabilities)
  where
    results = reportResults report
    basePassed capability =
      maybe False ((== Just True) . resultPassed) (Map.lookup capability results)

-- | The conformance level of a report.
--
-- The level is @FULL@ when every detected capability passed, @BASE+PARTIAL@
-- when all five base capabilities passed but a detected extended capability
-- did not, @BASE@ when at least one base capability passed and the base set
-- did not fully pass, and @NONE@ otherwise.
conformanceLevel :: CapabilityReport -> Text
conformanceLevel report
  | passedAll report = "FULL"
  | passedAllBase report = "BASE+PARTIAL"
  | anyBasePassed report = "BASE"
  | otherwise = "NONE"

-- | Render a report as text.
--
-- The text names the saver, then prints a base section and an extended
-- section with one status per capability: @passed@, @failed@ with the number
-- of failed checks, @skipped@ or @(not implemented)@. It ends with the line
-- @Result: <level> (<passed>/<detected>)@, which counts only the detected
-- capabilities.
renderReport :: CapabilityReport -> Text
renderReport report =
  Text.unlines $
    ("Checkpointer Validation: " <> reportSaverName report)
      : section "BASE CAPABILITIES" baseCapabilities
      <> section "EXTENDED CAPABILITIES" extendedCapabilities
      <> [resultLine]
  where
    results = reportResults report
    detected = filter resultDetected (Map.elems results)
    passedCount = length (filter ((== Just True) . resultPassed) detected)
    resultLine =
      "Result: "
        <> conformanceLevel report
        <> " ("
        <> Text.pack (show passedCount)
        <> "/"
        <> Text.pack (show (length detected))
        <> ")"

    section title capabilities =
      title : map (statusLine results) (sortedCapabilities capabilities)

-- | The capabilities of a section, ordered by their rendered name.
sortedCapabilities :: Set.Set Capability -> [Capability]
sortedCapabilities = sortOn capabilityName . Set.toList

-- | Render one capability status line.
statusLine :: Map Capability CapabilityResult -> Capability -> Text
statusLine results capability =
  "  " <> capabilityName capability <> ": " <> status
  where
    status =
      case Map.lookup capability results of
        Nothing -> "skipped"
        Just result
          | not (resultDetected result) -> "(not implemented)"
          | resultPassed result == Just True -> "passed"
          | resultPassed result == Just False ->
              "failed (" <> Text.pack (show (resultTestsFailed result)) <> " failed)"
          | otherwise -> "skipped"

-- | Render a report as JSON.
--
-- The object has the keys @checkpointer_name@, @conformance_level@ and
-- @results@. The @results@ object has one entry per capability name, each
-- with @detected@, @passed@, @tests_passed@, @tests_failed@,
-- @tests_skipped@ and @failures@. A skipped capability has a null
-- @passed@.
reportToJSON :: CapabilityReport -> Value
reportToJSON report =
  object
    [ "checkpointer_name" .= reportSaverName report
    , "conformance_level" .= conformanceLevel report
    , "results"
        .= Map.fromList
          [ (capabilityName capability, resultToJSON result)
          | (capability, result) <- Map.toList (reportResults report)
          ]
    ]
  where
    resultToJSON result =
      object
        [ "detected" .= resultDetected result
        , "passed" .= resultPassed result
        , "tests_passed" .= resultTestsPassed result
        , "tests_failed" .= resultTestsFailed result
        , "tests_skipped" .= resultTestsSkipped result
        , "failures" .= resultFailures result
        ]

-- | The callbacks a validation run uses to report its progress.
--
-- The run announces the start of a capability with its name and whether it
-- was detected, the result of each check with its capability, its name,
-- whether it passed and the optional failure message, and the end of a
-- capability with its name.
data Progress = Progress
  { -- | Start a capability, with its name and whether it was detected.
    progressCapabilityStart :: Capability -> Bool -> IO ()
  , -- | Report one check: its capability, its name, whether it passed and the
    -- optional failure message.
    progressCheckResult :: Capability -> Text -> Bool -> Maybe Text -> IO ()
  , -- | End a capability, with its name.
    progressCapabilityEnd :: Capability -> IO ()
  }

-- | A progress mode that writes nothing.
quietProgress :: Progress
quietProgress =
  Progress
    { progressCapabilityStart = \_ _ -> pure ()
    , progressCheckResult = \_ _ _ _ -> pure ()
    , progressCapabilityEnd = \_ -> pure ()
    }

-- | A progress mode that writes one mark per check: @.@ for a pass and @F@
-- for a failure, then a newline at the end of the capability. A capability
-- that was not detected is written as @⊘ <name> (not implemented)@.
dotProgress :: (Text -> IO ()) -> Progress
dotProgress write =
  Progress
    { progressCapabilityStart = \capability detected ->
        if detected then pure () else write (missingCapability capability)
    , progressCheckResult = \_ _ passed _ ->
        write (if passed then "." else "F")
    , progressCapabilityEnd = \_ -> write "\n"
    }

-- | A progress mode that writes one line per check, @✓ <name>@ for a pass and
-- @✗ <name>@ for a failure, and indents each line of a failure message below
-- it. A capability that was not detected is written as
-- @⊘ <name> (not implemented)@.
verboseProgress :: (Text -> IO ()) -> Progress
verboseProgress write =
  Progress
    { progressCapabilityStart = \capability detected ->
        if detected
          then pure ()
          else write (missingCapability capability <> "\n")
    , progressCheckResult = \_ name passed failure -> do
        if passed
          then write ("✓ " <> name <> "\n")
          else do
            write ("✗ " <> name <> "\n")
            mapM_
              (\line -> write ("    " <> line <> "\n"))
              (maybe [] Text.lines failure)
    , progressCapabilityEnd = \_ -> pure ()
    }

-- | The dot-mode marker of a capability no saver detected.
missingCapability :: Capability -> Text
missingCapability capability =
  "⊘ " <> capabilityName capability <> " (not implemented)"
