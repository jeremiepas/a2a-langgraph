{-# LANGUAGE OverloadedStrings #-}

module LangGraph.StreamSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import LangGraph.Stream.Channel (StreamChannel, channelDrain, channelSubscribe)
import LangGraph.Stream.Lifecycle
  ( LifecyclePayload (..)
  , SubgraphRunStream
  , SubgraphStatus (..)
  , lifecycleTransformer
  , subgraphExtensions
  , subgraphGraphName
  , subgraphPath
  , subgraphStatus
  , subgraphTransformer
  )
import LangGraph.Stream.Mux (muxRequestedModes, projectionChannel)
import LangGraph.Stream.Run
  ( lookupProjection
  , newRunStream
  , runEvents
  , runMux
  , runOutput
  , runPull
  )
import LangGraph.Stream.Source (streamOfList)
import LangGraph.Stream.Transformers
  ( MessageStream (..)
  , messagesTransformer
  , valuesTransformer
  )
import LangGraph.Stream.Types
  ( EventMethod (..)
  , MessageChunk (..)
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  )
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

  describe "the end-to-end run of a two-level nested graph" $ do
    it "yields values, messages and lifecycle, numbers the raw log, handles both levels and ends on the final state" $ do
      let rootState = object ["step" .= ("root" :: Text)]
          finalState = object ["step" .= ("done" :: Text)]
          whole =
            object
              [ "id" .= ("msg-1" :: Text)
              , "type" .= ("ai" :: Text)
              , "content" .= ("hello" :: Text)
              ]
          meta = object ["run_id" .= ("msg-1" :: Text), "langgraph_node" .= ("agent" :: Text)]
          started :: Text -> Value
          started tid =
            object
              [ "id" .= tid
              , "name" .= ("tool" :: Text)
              , "input" .= Null
              , "triggers" .= ([] :: [Text])
              ]
          finished :: Text -> Value
          finished tid =
            object
              [ "id" .= tid
              , "name" .= ("agent" :: Text)
              , "error" .= Null
              , "interrupts" .= ([] :: [Value])
              , "result" .= object []
              ]
      source <-
        streamOfList
          [ StreamPart (Namespace []) (PayloadValues rootState [])
          , StreamPart (Namespace []) (PayloadMessages (MessageWhole whole) meta)
          , StreamPart (Namespace ["child:c1"]) (PayloadTasks (started "t-child"))
          , StreamPart (Namespace ["child:c1", "grand:g1"]) (PayloadTasks (started "t-grand"))
          , StreamPart (Namespace ["child:c1"]) (PayloadTasks (finished "g1"))
          , StreamPart (Namespace []) (PayloadTasks (finished "c1"))
          , StreamPart (Namespace []) (PayloadValues finalState [])
          ]
      run <-
        newRunStream
          (Namespace [])
          [valuesTransformer, messagesTransformer, lifecycleTransformer, subgraphTransformer]
          source
      -- Subscribe before any pull: a push before a subscriber exists is dropped.
      valuesCh <- lookupProjection "values" run :: IO (StreamChannel Value)
      _ <- channelSubscribe valuesCh
      messagesCh <- lookupProjection "messages" run :: IO (StreamChannel MessageStream)
      _ <- channelSubscribe messagesCh
      lifecycleCh <- lookupProjection "lifecycle" run :: IO (StreamChannel LifecyclePayload)
      _ <- channelSubscribe lifecycleCh
      subgraphsCh <- lookupProjection "subgraphs" run :: IO (StreamChannel SubgraphRunStream)
      _ <- channelSubscribe subgraphsCh
      _ <- channelSubscribe (runEvents run)
      -- The root values and the whole message.
      _ <- runPull run
      _ <- runPull run
      -- The start of the direct child creates its handle at the root.
      _ <- runPull run
      childHandles <- channelDrain subgraphsCh
      childHandle <- case childHandles of
        [h] -> pure h
        _ -> fail ("expected one child handle, got " <> show (length childHandles))
      grandCh <- case Map.lookup "subgraphs" (subgraphExtensions childHandle) >>= projectionChannel of
        Just ch -> pure ch
        Nothing -> fail "the child handle has no subgraphs projection"
      _ <- channelSubscribe grandCh
      -- The start of the grandchild creates its handle on the child handle.
      _ <- runPull run
      grandHandles <- channelDrain grandCh
      grandHandle <- case grandHandles of
        [h] -> pure h
        _ -> fail ("expected one grandchild handle, got " <> show (length grandHandles))
      -- The two task results, then the final state.
      _ <- runPull run
      _ <- runPull run
      _ <- runPull run
      ended <- runPull run
      out <- runOutput run
      values <- channelDrain valuesCh
      messages <- channelDrain messagesCh
      lifecycle <- channelDrain lifecycleCh
      logged <- channelDrain (runEvents run)
      msg <- case messages of
        [m] -> pure m
        _ -> fail ("expected one message, got " <> show (length messages))
      msgText <- msgOutput msg
      childStatus <- subgraphStatus childHandle
      grandStatus <- subgraphStatus grandHandle
      ended `shouldBe` False
      out `shouldBe` Just finalState
      values `shouldBe` [rootState, finalState]
      msgText `shouldBe` Just "hello"
      map lifecycleEvent lifecycle
        `shouldBe` [SubgraphStarted, SubgraphStarted, SubgraphCompleted, SubgraphCompleted]
      map lifecycleNamespace lifecycle
        `shouldBe` [ ["child:c1"]
                   , ["child:c1", "grand:g1"]
                   , ["child:c1", "grand:g1"]
                   , ["child:c1"]
                   ]
      map eventSeq logged `shouldBe` [Just 1, Just 2, Just 3]
      map (eventMethodName . eventMethod) logged `shouldBe` ["values", "messages", "values"]
      subgraphPath childHandle `shouldBe` ["child:c1"]
      subgraphGraphName childHandle `shouldBe` Just "child"
      subgraphPath grandHandle `shouldBe` ["child:c1", "grand:g1"]
      subgraphGraphName grandHandle `shouldBe` Just "grand"
      (childStatus, grandStatus) `shouldBe` (SubgraphCompleted, SubgraphCompleted)
      muxRequestedModes (runMux run) `shouldBe` [StreamValues, StreamMessages, StreamTasks]
