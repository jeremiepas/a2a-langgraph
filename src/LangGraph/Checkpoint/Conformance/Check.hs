-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | One check of the conformance suite and its runner.
module LangGraph.Checkpoint.Conformance.Check
  ( -- * Checks
    Check (..)

    -- * Running
  , runCheck
  ) where

import Control.Exception
  ( AsyncException
  , SomeException (..)
  , catch
  , displayException
  , fromException
  , throwIO
  )
import Data.Text (Text)
import Data.Text qualified as Text
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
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

-- | Run one check against a saver. 'Nothing' stays a pass and a 'Just'
-- message stays a failure; a synchronous exception becomes a failure whose
-- message names the check and renders the exception with
-- 'displayException'. An asynchronous exception is rethrown so cancellation
-- and timeouts are not swallowed.
runCheck :: saver -> Check saver -> IO (Maybe Text)
runCheck saver check =
  catch
    (checkRun check saver)
    ( \someException@(SomeException exception) ->
        case fromException someException :: Maybe AsyncException of
          Just async -> throwIO async
          Nothing ->
            pure
              ( Just
                  ( checkName check
                      <> ": "
                      <> Text.pack (displayException exception)
                  )
              )
    )
