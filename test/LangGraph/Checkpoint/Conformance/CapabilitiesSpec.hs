module LangGraph.Checkpoint.Conformance.CapabilitiesSpec (spec) where

import Data.Foldable (toList)
import LangGraph.Checkpoint.Conformance.Capabilities
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The partition of the nine capabilities and the round-trip of their names.
spec :: Spec
spec = describe "capabilities" $ do
  it "partitions the nine capabilities into five base and four extended" $ do
    toList baseCapabilities
      `shouldBe` [ CapPut
                 , CapPutWrites
                 , CapGetTuple
                 , CapList
                 , CapDeleteThread
                 ]
    toList extendedCapabilities
      `shouldBe` [ CapDeleteForRuns
                 , CapCopyThread
                 , CapPrune
                 , CapDeltaChannelHistory
                 ]
    length (toList baseCapabilities) `shouldBe` 5
    length (toList extendedCapabilities) `shouldBe` 4
    length (toList allCapabilities) `shouldBe` 9
    toList allCapabilities
      `shouldBe` toList baseCapabilities <> toList extendedCapabilities

  it "round-trips every capability name and rejects snapshot" $ do
    let capabilities = [minBound .. maxBound]
    map capabilityName capabilities
      `shouldBe` [ "put"
                 , "put_writes"
                 , "get_tuple"
                 , "list"
                 , "delete_thread"
                 , "delete_for_runs"
                 , "copy_thread"
                 , "prune"
                 , "delta_channel_history"
                 ]
    map (\capability -> capabilityFromName (capabilityName capability)) capabilities
      `shouldBe` map Right capabilities
    capabilityFromName "copy_thread" `shouldBe` Right CapCopyThread

  it "rejects snapshot as an unknown capability" $ do
    capabilityFromName "snapshot" `shouldBe` Left "snapshot"

  it "detects the base five and reports four missing" $ do
    let detection = detectCapabilities baseCapabilities
    detected detection `shouldBe` baseCapabilities
    missing detection `shouldBe` extendedCapabilities
