-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The validation run that executes the selected capability groups.
module LangGraph.Checkpoint.Conformance.Validate
  ( -- * Options
    ValidateOptions (..)
  , defaultValidateOptions

    -- * Running
  , validate
  ) where

import Control.Exception (bracket)
import Data.Map qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Base (CheckpointSaver)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
  , allCapabilities
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest (..)
  )
import LangGraph.Checkpoint.Conformance.Report
  ( CapabilityReport (..)
  , CapabilityResult (..)
  , Progress (..)
  , quietProgress
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , checksFor
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue
  )

-- | The options of a validation run.
data ValidateOptions = ValidateOptions
  { -- | The capabilities to run. @Nothing@ considers all nine capabilities;
    -- @Just@ a set runs only the capabilities in the set.
    validateSelection :: Maybe (Set Capability)
  , -- | The progress callbacks the run invokes.
    validateProgress :: Progress
  }

-- | The default options: consider all nine capabilities and report no
-- progress.
defaultValidateOptions :: ValidateOptions
defaultValidateOptions =
  ValidateOptions
    { validateSelection = Nothing
    , validateProgress = quietProgress
    }

-- | Run the validation suite against a registered saver and return its report.
--
-- A declared and selected capability gets one fresh saver from
-- 'registeredNewSaver' and runs its group once. A capability that is not
-- selected, is skipped or is not declared is recorded as not detected, not
-- passed and skipped, and creates no saver. The report always holds one entry
-- for each of the nine capabilities, and the registration's lifespan starts
-- once before the first group and ends once after the last.
validate ::
  ConformanceValue v =>
  CheckpointerTest (CheckpointSaver v) ->
  ValidateOptions ->
  IO CapabilityReport
validate registration options =
  withLifespan (registeredLifespan registration) $ do
    results <- mapM runCapability (Set.toAscList allCapabilities)
    pure
      CapabilityReport
        { reportSaverName = registeredName registration
        , reportResults =
            Map.fromList
              [ (resultCapability result, result)
              | result <- results
              ]
        }
  where
    selection =
      case validateSelection options of
        Nothing -> allCapabilities
        Just selected -> selected `Set.intersection` allCapabilities

    progress = validateProgress options

    runCapability capability
      | not (planned capability) = do
          progressCapabilityStart progress capability False
          progressCapabilityEnd progress capability
          pure (blockedResult capability)
      | otherwise = do
          progressCapabilityStart progress capability True
          saver <- registeredNewSaver registration
          outcomes <- mapM (runOne saver) (checksFor capability)
          progressCapabilityEnd progress capability
          pure (aggregateResult capability outcomes)

    runOne saver check = do
      outcome <- runCheck saver check
      progressCheckResult
        progress
        (checkCapability check)
        (checkName check)
        (isNothing outcome)
        outcome
      pure outcome

    planned capability =
      Set.member capability selection
        && Set.member capability (registeredCapabilities registration)
        && not (Set.member capability (registeredSkipped registration))

-- | The entry for a capability that did not run.
blockedResult :: Capability -> CapabilityResult
blockedResult capability =
  CapabilityResult
    { resultCapability = capability
    , resultDetected = False
    , resultPassed = Nothing
    , resultTestsPassed = 0
    , resultTestsFailed = 0
    , resultTestsSkipped = 1
    , resultFailures = []
    }

-- | The entry for a capability whose group ran, built from its check
-- outcomes. A group passes exactly when no check failed.
aggregateResult :: Capability -> [Maybe Text] -> CapabilityResult
aggregateResult capability outcomes =
  CapabilityResult
    { resultCapability = capability
    , resultDetected = True
    , resultPassed = Just (null failures)
    , resultTestsPassed = length (filter isNothing outcomes)
    , resultTestsFailed = length failures
    , resultTestsSkipped = 0
    , resultFailures = failures
    }
  where
    failures = [message | Just message <- outcomes]

-- | Acquire the lifespan, run the whole validation and release the lifespan
-- even when a check throws.
withLifespan :: IO (IO ()) -> IO a -> IO a
withLifespan lifespan run =
  bracket lifespan id (const run)
