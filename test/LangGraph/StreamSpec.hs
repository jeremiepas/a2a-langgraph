{-# LANGUAGE OverloadedStrings #-}

module LangGraph.StreamSpec (spec) where

import Data.Aeson (Value (Null))
import qualified Data.Map as Map
import Data.Proxy (Proxy (..))
import qualified LangGraph.Stream as Stream
import LangGraph.Types (StreamMode (..))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the umbrella module @LangGraph.Stream@.
--
-- The first two tests take every name and payload type through the umbrella, so
-- a name that is no longer re-exported stops the build. The last two check that
-- every payload maps to its mode and that @StreamMode@, the one mode type of
-- @LangGraph.Types@, carries every wire name.
spec :: Spec
spec = describe "LangGraph.Stream" $ do
  it "re-exports the fourteen synchronous names of Python's stream package" $ do
    let _types =
          ( Proxy :: Proxy Stream.RunStream
          , Proxy :: Proxy Stream.SubgraphRunStream
          , Proxy :: Proxy Stream.ProtocolEvent
          , Proxy :: Proxy Stream.StreamChannel
          , Proxy :: Proxy Stream.StreamTransformer
          , Proxy :: Proxy Stream.LifecyclePayload
          , Proxy :: Proxy Stream.SubgraphStatus
          )
        _functions =
          Stream.checkpointsTransformer
            `seq` Stream.customTransformer
            `seq` Stream.debugTransformer
            `seq` Stream.lifecycleTransformer
            `seq` Stream.subgraphTransformer
            `seq` Stream.tasksTransformer
            `seq` Stream.updatesTransformer
            `seq` (1 :: Int)
    _types `seq` _functions `shouldBe` 1

  it "re-exports the payload types and their constructors" $ do
    let _payloads =
          ( Stream.PayloadValues Null []
          , Stream.PayloadUpdates Map.empty
          , Stream.PayloadMessages (Stream.MessageWhole Null) Null
          , Stream.PayloadCustom Null
          , Stream.PayloadCheckpoints Null
          , Stream.PayloadTasks Null
          , Stream.PayloadDebug Null
          , Stream.PayloadTools Null
          )
        _envelopes =
          ( Stream.StreamPart (Stream.Namespace []) (Stream.PayloadCustom Null)
          , Stream.TaskStarted "t" "n" Null []
          , Stream.DebugCheckpoint 1 2 Null
          , Stream.ToolStarted "c" "tool" Nothing
          , Stream.EventMethod "custom"
          , Stream.EventPart (Stream.PayloadCustom Null)
          , Stream.EventRaw Null
          )
    _payloads `seq` _envelopes `seq` (1 :: Int) `shouldBe` 1

  it "maps each payload to its stream mode" $ do
    let parts =
          map (Stream.StreamPart (Stream.Namespace []))
            [ Stream.PayloadValues Null []
            , Stream.PayloadUpdates Map.empty
            , Stream.PayloadMessages (Stream.MessageWhole Null) Null
            , Stream.PayloadCustom Null
            , Stream.PayloadCheckpoints Null
            , Stream.PayloadTasks Null
            , Stream.PayloadDebug Null
            , Stream.PayloadTools Null
            ]
    map Stream.partMode parts
      `shouldBe` [ StreamValues
                 , StreamUpdates
                 , StreamMessages
                 , StreamCustom
                 , StreamCheckpoints
                 , StreamTasks
                 , StreamDebug
                 , StreamTools
                 ]

  it "gives each mode of LangGraph.Types.StreamMode its wire name" $ do
    map Stream.streamModeName
      [ StreamValues
      , StreamUpdates
      , StreamMessages
      , StreamCustom
      , StreamCheckpoints
      , StreamTasks
      , StreamDebug
      , StreamTools
      ]
      `shouldBe` [ "values"
                 , "updates"
                 , "messages"
                 , "custom"
                 , "checkpoints"
                 , "tasks"
                 , "debug"
                 , "tools"
                 ]
