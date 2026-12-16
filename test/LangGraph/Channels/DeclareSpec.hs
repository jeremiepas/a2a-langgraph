{-# LANGUAGE TypeFamilies #-}

module LangGraph.Channels.DeclareSpec (spec) where

import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Channels.Declare
  ( StateSpec
  , assembleState
  , availableNames
  , checkpointMap
  , copyChans
  , consumeChans
  , finishChans
  , restoreChans
  , stepChannels
  , mkField
  , mkStateSpec
  )
import LangGraph.Channels.LastValue
  ( LastValue
  , newLastValue
  , LastValueAfterFinish
  , newLastValueAfterFinish
  )
import LangGraph.Channels.Topic (Topic, newTopic)
import LangGraph.Checkpoint.Serde.Base (TypedValue, dumpsTyped)
import LangGraph.Checkpoint.Serde.JsonPlus ()
import qualified LangGraph.Types as Types
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The state of the run: the topic of the messages and the last value of the
--   step counter.
data State = State
  { stateMessages :: [Text]
  , stateStep :: Int
  }
  deriving (Eq, Show)

-- | The updates of one step: the writes to the topic of the messages and the
--   writes to the last value of the step counter.
data Update = Update
  { updateMessages :: Maybe [[Text]]
  , updateStep :: Maybe [Types.ChannelUpdate Int]
  }
  deriving (Eq, Show)

-- | The declaration of the channels of the test state: a topic of 'Text'
--   messages and a last value of an 'Int' step counter.
stateSpec :: StateSpec State Update
stateSpec = mkStateSpec (State [] 0)
  [ mkField "messages" (newTopic :: Topic Text)
      (\state value -> state { stateMessages = value })
      []
      (\update -> updateMessages update)
  , mkField "step" (newLastValue "step" :: LastValue Int)
      (\state value -> state { stateStep = value })
      0
      (\update -> updateStep update)
  ]

-- | The state of the run holding the value made available only after finish.
data FinishState = FinishState
  { finishStateValue :: Int
  }
  deriving (Eq, Show)

-- | The updates of one step: the writes to the last value after finish channel.
data FinishUpdate = FinishUpdate
  { finishUpdateValue :: Maybe [Types.ChannelUpdate Int]
  }
  deriving (Eq, Show)

-- | The declaration of the channels of the after-finish state: a last value
--   after finish channel of an 'Int' value.
afterFinishSpec :: StateSpec FinishState FinishUpdate
afterFinishSpec = mkStateSpec (FinishState 0)
  [ mkField "value" (newLastValueAfterFinish "value" :: LastValueAfterFinish Int)
      (\state value -> state { finishStateValue = value })
      0
      (\update -> finishUpdateValue update)
  ]

-- | Apply the updates of one step to the channels of a spec, failing the test
--   on an unexpected error.
stepSpec :: StateSpec State Update -> Update -> IO (StateSpec State Update, Bool)
stepSpec declared updates = case stepChannels declared updates of
  Right result -> return result
  Left failure -> fail $ "unexpected step error: " ++ show failure

-- | Apply the updates of one step to the channels of the after-finish spec,
--   failing the test on an unexpected error.
finishStepSpec ::
  StateSpec FinishState FinishUpdate -> FinishUpdate -> IO (StateSpec FinishState FinishUpdate, Bool)
finishStepSpec declared updates = case stepChannels declared updates of
  Right result -> return result
  Left failure -> fail $ "unexpected step error: " ++ show failure

-- | Restore the channels of a spec from a checkpoint map, failing the test on
--   an unexpected error.
restoreSpec :: StateSpec State Update -> Map.Map Text TypedValue -> IO (StateSpec State Update)
restoreSpec declared stored = case restoreChans declared stored of
  Right result -> return result
  Left failure -> fail $ "unexpected restore error: " ++ show failure

-- | Consume the channels of a spec, failing the test on an unexpected error.
consumeSpec :: StateSpec s u -> IO (StateSpec s u, Bool)
consumeSpec declared = case consumeChans declared of
  Right result -> return result
  Left failure -> fail $ "unexpected consume error: " ++ show failure

-- | Finish the channels of a spec, failing the test on an unexpected error.
finishSpec :: StateSpec s u -> IO (StateSpec s u, Bool)
finishSpec declared = case finishChans declared of
  Right result -> return result
  Left failure -> fail $ "unexpected finish error: " ++ show failure

-- | The tests of the declaration of the channels of a typed state.
spec :: Spec
spec = describe "LangGraph.Channels.Declare" $ do
  describe "a two-channel declaration" $ do
    it "lists both channels and reports each availability" $ do
      availableNames stateSpec `shouldBe` []
      (updated, _) <- stepSpec
        stateSpec
        (Update (Just [["hi"]]) (Just [Types.ChannelUpdateValue 1]))
      availableNames updated `shouldBe` ["messages", "step"]
    it "applies the updates of a step and assembles the state" $ do
      (updated, changed) <- stepSpec stateSpec (Update (Just [["hi"]]) Nothing)
      changed `shouldBe` True
      assembleState updated `shouldBe` State ["hi"] 0
      availableNames updated `shouldBe` ["messages"]
    it "keeps the earlier channel available across steps" $ do
      (updated, _) <- stepSpec stateSpec (Update (Just [["hi"]]) Nothing)
      (second, _) <- stepSpec updated (Update Nothing (Just [Types.ChannelUpdateValue 1]))
      assembleState second `shouldBe` State ["hi"] 1
      availableNames second `shouldBe` ["messages", "step"]
  describe "consume, finish and copy of the channels" $ do
    it "a finished after-finish channel becomes available through the declaration" $ do
      (updated, changed) <-
        finishStepSpec afterFinishSpec (FinishUpdate (Just [Types.ChannelUpdateValue 7]))
      changed `shouldBe` True
      availableNames updated `shouldBe` []
      (finished, finishedChanged) <- finishSpec updated
      finishedChanged `shouldBe` True
      availableNames finished `shouldBe` ["value"]
      assembleState finished `shouldBe` FinishState 7
      (consumed, consumedChanged) <- consumeSpec finished
      consumedChanged `shouldBe` True
      availableNames consumed `shouldBe` []
    it "a copied record does not share its channel values" $ do
      (updated, _) <-
        stepSpec stateSpec (Update (Just [["hi"]]) (Just [Types.ChannelUpdateValue 1]))
      let copy = copyChans updated
      (copyUpdated, _) <-
        stepSpec copy (Update (Just [["there"]]) (Just [Types.ChannelUpdateValue 2]))
      assembleState copyUpdated `shouldBe` State ["there"] 2
      assembleState updated `shouldBe` State ["hi"] 1
      availableNames updated `shouldBe` ["messages", "step"]
  describe "the checkpoint map" $ do
    it "is empty when the channels are empty" $ do
      checkpointMap stateSpec `shouldBe` Map.empty
    it "round-trips the channels of an updated spec" $ do
      (updated, _) <- stepSpec
        stateSpec
        (Update (Just [["hi"]]) (Just [Types.ChannelUpdateValue 1]))
      checkpointMap updated
        `shouldBe`
          Map.fromList
            [ ("messages", dumpsTyped (["hi"] :: [Text]))
            , ("step", dumpsTyped (1 :: Int))
            ]
      restored <- restoreSpec updated (checkpointMap updated)
      assembleState restored `shouldBe` State ["hi"] 1
      availableNames restored `shouldBe` ["messages", "step"]
