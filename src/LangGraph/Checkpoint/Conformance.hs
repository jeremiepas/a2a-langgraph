-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from LangGraph (https://github.com/langchain-ai/langgraph, commit
-- 3e3dbd4), distributed under the MIT License. See the LICENSE file for the
-- MIT permission text.
--
-- | A reusable conformance suite for checkpoint savers.
--
-- A saver is registered with a @CheckpointerTest@ and the suite is built with
-- @conformanceSpec@ or run with @validate@.
module LangGraph.Checkpoint.Conformance
  ( -- * The hspec suite
    conformanceSpec
  , conformanceSpecWith

    -- * The validation run
  , ValidateOptions (..)
  , defaultValidateOptions
  , validate
  ) where

import Control.Exception (bracket)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import LangGraph.Checkpoint.Base (CheckpointSaver)
import LangGraph.Checkpoint.Conformance.Capabilities
  ( Capability
  , allCapabilities
  , capabilityName
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( CheckpointerTest (..)
  )
import LangGraph.Checkpoint.Conformance.Spec
  ( Check (..)
  , checksFor
  , runCheck
  )
import LangGraph.Checkpoint.Conformance.Validate
  ( ValidateOptions (..)
  , defaultValidateOptions
  , validate
  )
import LangGraph.Checkpoint.Conformance.Value
  ( ConformanceValue
  )
import Test.Hspec
  ( Spec
  , SpecWith
  , aroundAll
  , aroundAll_
  , describe
  , it
  , shouldBe
  )

-- | Build the conformance suite for every capability the registration
-- declares and does not skip.
--
-- Each capability gets one @describe@ block and one fresh saver from
-- 'registeredNewSaver', so the checks of a capability share a saver and no two
-- capabilities share one. The registration's lifespan starts once before the
-- first block and ends once after the last; a skipped capability has no block
-- and creates no saver.
conformanceSpec ::
  ConformanceValue v => CheckpointerTest (CheckpointSaver v) -> Spec
conformanceSpec = conformanceSpecWith allCapabilities

-- | Build the conformance suite for the given selection of capabilities.
--
-- A capability outside 'allCapabilities' is ignored. As with
-- 'conformanceSpec', only a capability that is both declared and not skipped
-- gets a block, and each block creates its own saver.
conformanceSpecWith ::
  ConformanceValue v =>
  Set Capability ->
  CheckpointerTest (CheckpointSaver v) ->
  Spec
conformanceSpecWith selected registration =
  aroundAll_ (withLifespan (registeredLifespan registration)) $
    mapM_ (capabilityGroup selected registration) (Set.toAscList allCapabilities)

-- | Acquire the lifespan, run the whole suite and release the lifespan even
-- when a check throws.
withLifespan :: IO (IO ()) -> IO () -> IO ()
withLifespan lifespan run =
  bracket lifespan id (const run)

-- | The @describe@ block of one capability, or nothing when the capability is
-- not selected, not declared or skipped.
capabilityGroup ::
  ConformanceValue v =>
  Set Capability ->
  CheckpointerTest (CheckpointSaver v) ->
  Capability ->
  Spec
capabilityGroup selected registration capability
  | not (Set.member capability selected) = pure ()
  | not (Set.member capability (registeredCapabilities registration)) = pure ()
  | Set.member capability (registeredSkipped registration) = pure ()
  | otherwise =
      describe (Text.unpack (capabilityName capability)) $
        aroundAll
          (\runAll -> bracket (registeredNewSaver registration) (const (pure ())) runAll)
          (capabilityChecks capability)

-- | The examples of one capability. Every check is its own example so hspec
-- names the check that fails, and the examples share the block's saver. A
-- capability whose checks are not implemented yet still gets one example, so
-- its block creates its saver as the suite promises.
capabilityChecks ::
  ConformanceValue v => Capability -> SpecWith (CheckpointSaver v)
capabilityChecks capability =
  case checksFor capability of
    [] -> it "has no checks" (\_ -> pure () :: IO ())
    checks -> mapM_ checkExample checks

-- | Run one check as an example. A 'Just' message is a failure.
checkExample :: Check saver -> SpecWith saver
checkExample check =
  it (Text.unpack (checkName check)) $ \saver -> do
    result <- runCheck saver check
    result `shouldBe` Nothing
