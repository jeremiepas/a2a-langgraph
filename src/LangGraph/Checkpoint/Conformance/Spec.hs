-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The checks of the conformance suite and the registry of their groups.
module LangGraph.Checkpoint.Conformance.Spec
  ( -- * Checks
    Check (..)

    -- * Registry
  , checksFor

    -- * Running
  , runCheck
  ) where

import Control.Exception (SomeException (..), catch, displayException)
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (..)
  )

-- | One check of the conformance suite.
--
-- A check runs against the saver of its capability group and reports
-- 'Nothing' when it passes or a message naming what differs when it fails.
data Check saver = Check
  { -- | The name of the check, as the suite reports it.
    checkName :: Text
  , -- | The capability whose group the check belongs to.
    checkCapability :: Capability
  , -- | Run the check against a saver. 'Nothing' is a pass and a 'Just'
    -- message is a failure.
    checkRun :: saver -> IO (Maybe Text)
  }

-- | The checks of a capability group. A capability whose group is not
-- implemented yet has no check.
checksFor :: Capability -> [Check saver]
checksFor = \case
  CapPut -> []
  CapPutWrites -> []
  CapGetTuple -> []
  CapList -> []
  CapDeleteThread -> []
  CapDeleteForRuns -> []
  CapCopyThread -> []
  CapPrune -> []
  CapDeltaChannelHistory -> []

-- | Run one check against a saver. 'Nothing' stays a pass and a 'Just'
-- message stays a failure; a synchronous exception becomes a failure whose
-- message is the exception rendered by 'displayException'.
runCheck :: saver -> Check saver -> IO (Maybe Text)
runCheck saver check =
  catch
    (checkRun check saver)
    ( \(SomeException exception) ->
        pure (Just (Text.pack (displayException exception)))
    )
