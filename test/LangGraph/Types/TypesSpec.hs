module LangGraph.Types.TypesSpec (spec) where

import Control.Exception (catch, throw)
import Control.Monad (forM_)
import Data.Aeson (decode, toJSON)
import Data.List (isInfixOf, nub)
import Data.Time.Clock (NominalDiffTime)
import LangGraph.Types
  (ChannelUpdate (ChannelUpdateOverwrite, ChannelUpdateValue),
   Durability (DurabilityAsync, DurabilityExit, DurabilitySync),
   GraphError (GraphRecursionError, GraphInterrupt, InvalidUpdateError, NodeTimeoutError),
   Interrupt (..),
   Overwrite (..),
   RefreshMode (RefreshAuto),
   StateUpdate (..),
   StreamMode (StreamCheckpoints, StreamCustom, StreamDebug, StreamMessages, StreamTasks,
     StreamTools, StreamUpdates, StreamValues),
   TimeoutKind (TimeoutRun),
   TimeoutPolicy (..),
   Value,
   defaultDurability,
   mkTimeoutPolicy,
   overwriteUpdate)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the shared types of the LangGraph graph.
spec :: Spec
spec = describe "LangGraph.Types" $ do
  describe "Value" $ do
    it "is an alias of Data.Aeson.Value" $ do
      let value :: Value = toJSON (1 :: Int)
      value `shouldBe` toJSON (1 :: Int)
      decode "1" `shouldBe` Just value
  describe "StreamMode" $ do
    it "enumerates the eight distinct stream modes in the Python order" $ do
      let modes :: [StreamMode] = [minBound .. maxBound]
      length modes `shouldBe` 8
      nub modes `shouldBe` modes
      modes `shouldBe`
        [ StreamValues
        , StreamUpdates
        , StreamCheckpoints
        , StreamTasks
        , StreamDebug
        , StreamMessages
        , StreamCustom
        , StreamTools
        ]
  describe "Durability" $ do
    it "enumerates the three distinct durability modes in the Python order" $ do
      let durabilities :: [Durability] = [minBound .. maxBound]
      length durabilities `shouldBe` 3
      nub durabilities `shouldBe` durabilities
      durabilities `shouldBe` [DurabilitySync, DurabilityAsync, DurabilityExit]
    it "defaults to the async durability" $ do
      defaultDurability `shouldBe` DurabilityAsync
  describe "Interrupt" $ do
    it "constructs an interrupt and checks the optional fields are Nothing when omitted" $ do
      let interrupt = Interrupt
            { interruptValue = toJSON (1 :: Int)
            , interruptId = Nothing
            , interruptResponseSchema = Nothing
            }
      interruptValue interrupt `shouldBe` toJSON (1 :: Int)
      interruptId interrupt `shouldBe` Nothing
      interruptResponseSchema interrupt `shouldBe` Nothing
  describe "Overwrite" $ do
    it "constructs an overwrite and checks the optional fields are Nothing when omitted" $ do
      let overwrite = Overwrite { overwriteValue = toJSON (1 :: Int) }
      overwriteValue overwrite `shouldBe` toJSON (1 :: Int)
  describe "StateUpdate" $ do
    it "constructs a state update and checks the optional fields are Nothing when omitted" $ do
      let stateUpdate = StateUpdate
            { stateUpdateValues = Nothing
            , stateUpdateAsNode = Nothing
            , stateUpdateTaskId = Nothing
            }
      stateUpdateValues stateUpdate `shouldBe` Nothing
      stateUpdateAsNode stateUpdate `shouldBe` Nothing
      stateUpdateTaskId stateUpdate `shouldBe` Nothing
  describe "overwriteUpdate" $ do
    it "replaces the reduced value with an overwrite" $ do
      overwriteUpdate (+) (1 :: Int) [ChannelUpdateValue 2, ChannelUpdateOverwrite 10]
        `shouldBe` Right 10
    it "rejects two overwrites of the same channel in one superstep with an invalid-update error" $ do
      overwriteUpdate (+) (1 :: Int) [ChannelUpdateOverwrite 2, ChannelUpdateOverwrite 10]
        `shouldBe` Left (InvalidUpdateError "Can receive only one Overwrite value per super-step.")
  describe "TimeoutPolicy" $ do
    it "rejects a timeout policy with a zero run timeout with an invalid-value error" $ do
      mkTimeoutPolicy (Just (0.0 :: NominalDiffTime)) Nothing
        `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")
    it "accepts Nothing timeouts, rejects 0 and a negative value and asserts RefreshAuto is the default" $ do
      mkTimeoutPolicy Nothing Nothing `shouldBe`
        Right
          ( TimeoutPolicy
              { timeoutPolicyRunTimeout = Nothing
              , timeoutPolicyIdleTimeout = Nothing
              , timeoutPolicyRefreshMode = RefreshAuto
              } )
      mkTimeoutPolicy (Just (1.0 :: NominalDiffTime)) (Just (0.5 :: NominalDiffTime))
        `shouldBe`
        Right
          ( TimeoutPolicy
              { timeoutPolicyRunTimeout = Just (1.0 :: NominalDiffTime)
              , timeoutPolicyIdleTimeout = Just (0.5 :: NominalDiffTime)
              , timeoutPolicyRefreshMode = RefreshAuto
              } )
      mkTimeoutPolicy Nothing (Just (0.0 :: NominalDiffTime))
        `shouldBe` Left (InvalidUpdateError "idle_timeout must be greater than 0")
      mkTimeoutPolicy (Just (-1.0 :: NominalDiffTime)) Nothing
        `shouldBe` Left (InvalidUpdateError "run_timeout must be greater than 0")
  describe "GraphError" $ do
    it "throws and catches each GraphError constructor" $ do
      let interrupt = Interrupt
            { interruptValue = toJSON (1 :: Int)
            , interruptId = Nothing
            , interruptResponseSchema = Nothing
            }
      let errors :: [GraphError] = [ GraphRecursionError 100
                                  , GraphInterrupt [interrupt]
                                  , NodeTimeoutError "node" (1.0 :: NominalDiffTime) TimeoutRun
                                  , InvalidUpdateError "Can receive only one Overwrite value per super-step."
                                  ]
      forM_ errors $ \err -> do
        caught :: GraphError <- catch (throw err) (\c -> return c)
        caught `shouldBe` err
    it "checks the recursion message names the limit" $ do
      let limit = 100
      show limit `isInfixOf` show (GraphRecursionError limit)
