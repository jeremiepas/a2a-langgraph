-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | The managed values 'IsLastStep' and 'RemainingSteps'.
module LangGraph.Managed.IsLastStep
  ( IsLastStep
  , isLastStep
  , isLastStepSpec
  , RemainingSteps
  , remainingSteps
  , remainingStepsSpec
  ) where

import Data.Aeson qualified as Aeson
import LangGraph.Managed.Base (ManagedValueSpec (..))
import LangGraph.Scratchpad (PregelScratchpad (..))

-- | The type of a state field holding the managed value that is true exactly
-- when the current step is the last one before the stop step.
type IsLastStep = Bool

-- | Whether the current step equals the stop step minus one.
isLastStep :: PregelScratchpad -> IsLastStep
isLastStep pad = scratchpadStep pad == scratchpadStop pad - 1

-- | The managed value specification of 'IsLastStep'.
isLastStepSpec :: ManagedValueSpec
isLastStepSpec = ManagedValueSpec (Aeson.toJSON . isLastStep)

-- | The type of a state field holding the managed value equal to the number of
-- steps left before the stop step.
type RemainingSteps = Int

-- | The stop step minus the current step.
remainingSteps :: PregelScratchpad -> RemainingSteps
remainingSteps pad = scratchpadStop pad - scratchpadStep pad

-- | The managed value specification of 'RemainingSteps'.
remainingStepsSpec :: ManagedValueSpec
remainingStepsSpec = ManagedValueSpec (Aeson.toJSON . remainingSteps)
