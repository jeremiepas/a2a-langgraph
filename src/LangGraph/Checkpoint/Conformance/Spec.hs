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

import LangGraph.Checkpoint.Base (CheckpointSaver)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability (..)
  )
import LangGraph.Checkpoint.Conformance.Check
  ( Check (..)
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Spec.CopyThread
  ( copyThreadChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.DeleteForRuns
  ( deleteForRunsChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.DeleteThread
  ( deleteThreadChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.DeltaChannelHistory
  ( deltaChannelHistoryChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.GetTuple
  ( getTupleChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.List
  ( listChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.Prune
  ( pruneChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.Put
  ( putChecks
  )
import LangGraph.Checkpoint.Conformance.Spec.PutWrites
  ( putWritesChecks
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue
  )

-- | The checks of a capability group, shared by the hspec suite and the
-- validation run.
--
-- The nine groups hold 17, 10, 11, 16, 5, 7, 8, 8 and 10 checks, so every one
-- of the 92 checks appears in exactly one group.
checksFor :: ConformanceValue v => Capability -> [Check (CheckpointSaver v)]
checksFor = \case
  CapPut -> putChecks
  CapPutWrites -> putWritesChecks
  CapGetTuple -> getTupleChecks
  CapList -> listChecks
  CapDeleteThread -> deleteThreadChecks
  CapDeleteForRuns -> deleteForRunsChecks
  CapCopyThread -> copyThreadChecks
  CapPrune -> pruneChecks
  CapDeltaChannelHistory -> deltaChannelHistoryChecks
