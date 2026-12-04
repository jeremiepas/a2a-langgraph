-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | Registration of the checkpoint saver under test.
module LangGraph.Checkpoint.Conformance.Initializer
  ( -- * Registration
    CheckpointerTest (..)
  , checkpointerTest

    -- * Modifiers
  , declaring
  , skipping
  , withLifespan
  ) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
  , baseCapabilities
  )

-- | A checkpoint saver registered for the conformance suite.
--
-- The saver is created by 'registeredNewSaver' for each capability group, so
-- the groups never share a store. The lifespan in 'registeredLifespan' starts
-- once before the first group and ends once after the last.
data CheckpointerTest saver = CheckpointerTest
  { -- | The name the saver is reported under.
    registeredName :: Text
  , -- | Create a fresh saver. The action runs once per capability group.
    registeredNewSaver :: IO saver
  , -- | The capabilities the saver declares. A bare 'checkpointerTest'
    -- declares 'baseCapabilities'.
    registeredCapabilities :: Set Capability
  , -- | The capabilities the saver asks the suite to leave out.
    registeredSkipped :: Set Capability
  , -- | Acquire a resource and return its release. A bare 'checkpointerTest'
    -- uses a lifespan that does nothing.
    registeredLifespan :: IO (IO ())
  }

-- | Start a registration for a saver. The registration declares the five base
-- capabilities, skips none and uses a lifespan that does nothing.
checkpointerTest :: Text -> IO saver -> CheckpointerTest saver
checkpointerTest name newSaver =
  CheckpointerTest
    { registeredName = name
    , registeredNewSaver = newSaver
    , registeredCapabilities = baseCapabilities
    , registeredSkipped = Set.empty
    , registeredLifespan = pure (pure ())
    }

-- | Add capabilities to the set a registration declares.
declaring :: [Capability] -> CheckpointerTest saver -> CheckpointerTest saver
declaring capabilities registration =
  registration
    { registeredCapabilities =
        registeredCapabilities registration <> Set.fromList capabilities
    }

-- | Add capabilities to the set a registration skips.
skipping :: [Capability] -> CheckpointerTest saver -> CheckpointerTest saver
skipping capabilities registration =
  registration
    { registeredSkipped =
        registeredSkipped registration <> Set.fromList capabilities
    }

-- | Replace the lifespan of a registration. The lifespan starts once before
-- the first capability group and ends once after the last.
withLifespan :: IO (IO ()) -> CheckpointerTest saver -> CheckpointerTest saver
withLifespan lifespan registration =
  registration {registeredLifespan = lifespan}
