module LangGraph.Checkpoint.Conformance.InitializerSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Set qualified as Set
import LangGraph.Checkpoint.Conformance.Capabilities
  ( baseCapabilities
  , Capability (CapList, CapPrune)
  )
import LangGraph.Checkpoint.Conformance.Initializer
  ( checkpointerTest
  , declaring
  , registeredCapabilities
  , registeredLifespan
  , registeredName
  , registeredNewSaver
  , registeredSkipped
  , skipping
  , withLifespan
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | The defaults of a registration and the capability and lifespan modifiers.
spec :: Spec
spec = describe "initializer" $ do
  it "defaults to the five base capabilities and a no-op lifespan" $ do
    created <- newIORef (0 :: Int)
    let registration =
          checkpointerTest "InMemorySaver" (modifyIORef' created (+ 1))
    registeredName registration `shouldBe` "InMemorySaver"
    registeredCapabilities registration `shouldBe` baseCapabilities
    registeredSkipped registration `shouldBe` Set.empty
    release <- registeredLifespan registration
    release
    readIORef created `shouldReturn` 0

  it "adds prune with declaring and removes list with skipping" $ do
    let registration = checkpointerTest "InMemorySaver" (pure ())
        declared = declaring [CapPrune] registration
        skipped = skipping [CapList] declared
    registeredCapabilities declared
      `shouldBe` Set.insert CapPrune baseCapabilities
    registeredSkipped declared `shouldBe` Set.empty
    registeredCapabilities skipped
      `shouldBe` Set.insert CapPrune baseCapabilities
    registeredSkipped skipped `shouldBe` Set.singleton CapList

  it "installs a lifespan with withLifespan" $ do
    events <- newIORef ([] :: [String])
    let acquire = do
          modifyIORef' events (<> ["start"])
          pure (modifyIORef' events (<> ["end"]))
        registration =
          withLifespan acquire (checkpointerTest "InMemorySaver" (pure ()))
    registeredName registration `shouldBe` "InMemorySaver"
    registeredCapabilities registration `shouldBe` baseCapabilities
    release <- registeredLifespan registration
    readIORef events `shouldReturn` ["start"]
    release
    readIORef events `shouldReturn` ["start", "end"]

  it "keeps the saver action of a registration" $ do
    let registration = checkpointerTest "InMemorySaver" (pure (42 :: Int))
    registeredNewSaver registration `shouldReturn` 42
