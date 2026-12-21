{-# LANGUAGE OverloadedStrings #-}

module LangGraph.Stream.TypesSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Map as Map
import LangGraph.Stream.Types
import LangGraph.Types (Interrupt (..), StreamMode (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangGraph.Stream.Types" $ do
  it "builds one part per mode with its mode, namespace and payload" $ do
    let ns = Namespace ["sub", "graph"]
        pause = Interrupt (Aeson.String "pause") Nothing Nothing
        v = Aeson.object ["k" Aeson..= (1 :: Int)]
        cases =
          [ (StreamValues, PayloadValues v [pause])
          , (StreamUpdates, PayloadUpdates (Map.fromList [("node_a", v)]))
          , (StreamMessages, PayloadMessages (MessageDelta v) v)
          , (StreamMessages, PayloadMessages (MessageWhole v) v)
          , (StreamCustom, PayloadCustom v)
          , (StreamCheckpoints, PayloadCheckpoints v)
          , (StreamTasks, PayloadTasks v)
          , (StreamDebug, PayloadDebug v)
          , (StreamTools, PayloadTools v)
          ]
    mapM_
      ( \(mode, payload) -> do
          let part = StreamPart ns payload
          partMode part `shouldBe` mode
          partNamespace part `shouldBe` ns
          partPayload part `shouldBe` payload
      )
      cases
    map fst cases `shouldBe` [StreamValues, StreamUpdates, StreamMessages, StreamMessages, StreamCustom, StreamCheckpoints, StreamTasks, StreamDebug, StreamTools]
