-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | The capabilities a checkpoint saver can declare.
module LangGraph.Checkpoint.Conformance.Capabilities
  ( -- * Capabilities
    Capability (..)

    -- * Capability sets
  , baseCapabilities
  , extendedCapabilities
  , allCapabilities

    -- * Names
  , capabilityName
  , capabilityFromName

    -- * Detection
  , DetectedCapabilities (..)
  , detectCapabilities
  ) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | A capability a checkpoint saver may support.
data Capability
  = -- | Store a checkpoint.
    CapPut
  | -- | Store pending writes.
    CapPutWrites
  | -- | Read a checkpoint tuple.
    CapGetTuple
  | -- | List the checkpoints of a thread.
    CapList
  | -- | Delete a thread and its checkpoints.
    CapDeleteThread
  | -- | Delete the checkpoints of a set of runs.
    CapDeleteForRuns
  | -- | Copy a thread to another thread.
    CapCopyThread
  | -- | Prune the checkpoints of threads.
    CapPrune
  | -- | Walk the delta channel history of a checkpoint.
    CapDeltaChannelHistory
  deriving stock (Eq, Ord, Show, Bounded, Enum)

-- | The five capabilities every saver must support.
baseCapabilities :: Set Capability
baseCapabilities =
  Set.fromList
    [ CapPut
    , CapPutWrites
    , CapGetTuple
    , CapList
    , CapDeleteThread
    ]

-- | The four optional capabilities.
extendedCapabilities :: Set Capability
extendedCapabilities =
  Set.fromList
    [ CapDeleteForRuns
    , CapCopyThread
    , CapPrune
    , CapDeltaChannelHistory
    ]

-- | The nine capabilities, the union of the base and extended sets.
allCapabilities :: Set Capability
allCapabilities = baseCapabilities <> extendedCapabilities

-- | Render a capability as its Python name.
capabilityName :: Capability -> Text
capabilityName = \case
  CapPut -> "put"
  CapPutWrites -> "put_writes"
  CapGetTuple -> "get_tuple"
  CapList -> "list"
  CapDeleteThread -> "delete_thread"
  CapDeleteForRuns -> "delete_for_runs"
  CapCopyThread -> "copy_thread"
  CapPrune -> "prune"
  CapDeltaChannelHistory -> "delta_channel_history"

-- | Parse a capability from its Python name. A name outside the nine is
-- returned as @Left unknown@.
capabilityFromName :: Text -> Either Text Capability
capabilityFromName name = case name of
  "put" -> Right CapPut
  "put_writes" -> Right CapPutWrites
  "get_tuple" -> Right CapGetTuple
  "list" -> Right CapList
  "delete_thread" -> Right CapDeleteThread
  "delete_for_runs" -> Right CapDeleteForRuns
  "copy_thread" -> Right CapCopyThread
  "prune" -> Right CapPrune
  "delta_channel_history" -> Right CapDeltaChannelHistory
  unknown -> Left unknown

-- | The result of comparing the capabilities a saver declares with the nine
-- capabilities.
data DetectedCapabilities = DetectedCapabilities
  { -- | The capabilities the saver declares.
    detected :: Set Capability
  , -- | The capabilities of 'allCapabilities' the saver does not declare.
    missing :: Set Capability
  }
  deriving stock (Eq, Ord, Show)

-- | Compare the capabilities a saver declares with the nine capabilities. The
-- declared set is reported as detected and its complement within
-- 'allCapabilities' is reported as missing.
detectCapabilities :: Set Capability -> DetectedCapabilities
detectCapabilities declared =
  DetectedCapabilities
    { detected = declared
    , missing = allCapabilities `Set.difference` declared
    }
