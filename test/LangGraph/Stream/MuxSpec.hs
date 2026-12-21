module LangGraph.Stream.MuxSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO, toException, try)
import Control.Monad (unless, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Stream.Channel
  ( ChannelState (..)
  , StreamChannel
  , channelDrain
  , channelName
  , channelState
  , channelSubscribe
  , newChannel
  )
import LangGraph.Stream.Mux
import LangGraph.Stream.Types
  ( EventData (..)
  , EventMethod (..)
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  , convertToProtocolEvent
  )
import LangGraph.Types (StreamMode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import qualified Data.Aeson as Aeson

spec :: Spec
spec = describe "LangGraph.Stream.Mux" $ do
  describe "StreamTransformer" $ do
    it "builds a transformer record with every hook and calls each hook once" $ do
      calls <- newIORef ([] :: [Text])
      let note t = modifyIORef' calls (<> [t])
      ch <- newChannel "marker" :: IO (StreamChannel Text)
      let tr =
            (baseTransformer "probe")
              { stModes = [StreamValues]
              , stBeforeBuiltins = True
              , stNative = True
              , stInit = note "init" >> pure (Map.singleton "marker" (Projection ch))
              , stProcess = \_ -> note "process" >> pure False
              , stFinalize = note "finalize"
              , stFail = \_ -> note "fail"
              , stBind = \owner -> note ("bind:" <> owner)
              }
      ev <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadValues Aeson.Null []))
      projections <- stInit tr
      kept <- stProcess tr ev
      stFinalize tr
      stFail tr (toException (ErrorCall "boom"))
      stBind tr "owner"
      readIORef calls >>= (`shouldBe` ["init", "process", "finalize", "fail", "bind:owner"])
      (stName tr, stModes tr, stBeforeBuiltins tr, stNative tr, kept)
        `shouldBe` ("probe", [StreamValues], True, True, False)
      Map.keys projections `shouldBe` ["marker"]

    it "has an accepting, silent base transformer" $ do
      let tr = baseTransformer "base" :: StreamTransformer ()
      ev <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadCustom Aeson.Null))
      kept <- stProcess tr ev
      projections <- stInit tr
      stBind tr ()
      (kept, Map.null projections, stModes tr, stBeforeBuiltins tr, stNative tr)
        `shouldBe` (True, True, [], False, False)

    it "builds a transformer from a factory for a scope" $ do
      let factory :: TransformerFactory ()
          factory ns = pure (baseTransformer (foldr const "root" (namespaceSegments ns)))
      tr <- factory (Namespace ["child"])
      stName tr `shouldBe` "child"

  describe "newStreamMux" $ do
    let owning name key = \_ -> do
          ch <- newChannel key :: IO (StreamChannel Text)
          pure (baseTransformer name) {stInit = pure (Map.singleton key (Projection ch))}
    it "merges the projections and records each transformer by key" $ do
      mux <- newStreamMux (Namespace []) [owning "a" "values", owning "b" "updates"]
      Map.keys (muxProjections mux) `shouldBe` ["updates", "values"]
      fmap stName (muxOwnerOf mux "updates") `shouldBe` Just "b"
      map stName (muxTransformers mux) `shouldBe` ["a", "b"]
    let lane name pre = \_ -> pure (baseTransformer name) {stBeforeBuiltins = pre}
    it "places a pre-lane tap ahead of a default-lane tap supplied before it" $ do
      mux <- newStreamMux (Namespace []) [lane "default" False, lane "pre" True]
      map stName (muxTransformers mux) `shouldBe` ["pre", "default"]
    it "keeps the supplied order inside each lane" $ do
      mux <-
        newStreamMux
          (Namespace [])
          [lane "c" False, lane "a" True, lane "d" False, lane "b" True]
      map stName (muxTransformers mux) `shouldBe` ["a", "b", "c", "d"]
    it "rejects the values key contributed twice and names both owners" $ do
      r <- try (newStreamMux (Namespace []) [owning "first" "values", owning "second" "values"])
      case r of
        Left e -> e `shouldBe` DuplicateProjection "values" "first" "second"
        Right _ -> expectationFailure "expected DuplicateProjection"

  describe "muxPush" $ do
    let probe seen name verdict = \_ ->
          pure (baseTransformer name) {stProcess = \_ -> modifyIORef' seen (<> [name]) >> pure verdict}
    it "keeps the event when every transformer accepts it" $ do
      seen <- newIORef ([] :: [Text])
      mux <- newStreamMux (Namespace []) [probe seen "a" True, probe seen "b" True]
      ev <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadValues Aeson.Null []))
      kept <- muxPush mux ev
      kept `shouldBe` True
      readIORef seen >>= (`shouldBe` ["a", "b"])
    it "suppresses the event but still reaches every transformer after a rejection" $ do
      seen <- newIORef ([] :: [Text])
      mux <-
        newStreamMux
          (Namespace [])
          [probe seen "a" True, probe seen "b" False, probe seen "c" True]
      ev <- convertToProtocolEvent (StreamPart (Namespace []) (PayloadValues Aeson.Null []))
      kept <- muxPush mux ev
      kept `shouldBe` False
      readIORef seen >>= (`shouldBe` ["a", "b", "c"])

  describe "the root sequence number" $ do
    let part ns = StreamPart (Namespace ns) (PayloadValues Aeson.Null [])
        logged mux = do
          _ <- channelSubscribe (muxLog mux)
          pure (channelDrain (muxLog mux))
    it "numbers kept events from 1, strictly increasing" $ do
      mux <- newStreamMux (Namespace []) []
      drain <- logged mux
      mapM_ (\ns -> convertToProtocolEvent (part ns) >>= muxPush mux) [[], ["a"], ["b"]]
      evs <- drain
      map eventSeq evs `shouldBe` [Just 1, Just 2, Just 3]
    it "does not number or append an event a transformer rejected" $ do
      let reject _ = pure (baseTransformer "reject") {stProcess = \_ -> pure False}
      mux <- newStreamMux (Namespace []) [reject]
      drain <- logged mux
      ev <- convertToProtocolEvent (part [])
      _ <- muxPush mux ev
      drain >>= (`shouldBe` []) . map eventSeq
      ev2 <- convertToProtocolEvent (part [])
      muxPush mux ev2 >>= (`shouldBe` False)
    it "numbers an event forwarded during process before the event that caused it" $ do
      muxRef <- newIORef Nothing
      fired <- newIORef False
      effect <- convertToProtocolEvent (part ["forwarded"])
      cause <- convertToProtocolEvent (part [])
      let forwarder _ =
            pure
              (baseTransformer "forwarder")
                { stBind = writeIORef muxRef . Just
                , stProcess = \_ -> do
                    done <- readIORef fired
                    unless done $ do
                      writeIORef fired True
                      readIORef muxRef >>= mapM_ (`muxPush` effect)
                    pure True
                }
      mux <- newStreamMux (Namespace []) [forwarder]
      mapM_ (`stBind` mux) (muxTransformers mux)
      drain <- logged mux
      _ <- muxPush mux cause
      evs <- drain
      map eventNamespace evs `shouldBe` [["forwarded"], []]
      map eventSeq evs `shouldBe` [Just 1, Just 2]
    it "lets a child mux keep the root number of a forwarded event" $ do
      root <- newStreamMux (Namespace []) []
      child <- newChildStreamMux (Namespace ["sub"]) []
      muxIsRoot root `shouldBe` True
      muxIsRoot child `shouldBe` False
      drainRoot <- logged root
      drainChild <- logged child
      ev <- convertToProtocolEvent (part ["sub"])
      _ <- muxPush root ev
      rootEvs <- drainRoot
      map eventSeq rootEvs `shouldBe` [Just 1]
      numbered <- case rootEvs of
        [e] -> pure e
        _ -> expectationFailure "expected one root event" >> pure ev
      _ <- muxPush child numbered
      fwd <- drainChild
      map eventSeq fwd `shouldBe` [Just 1]
      fresh <- convertToProtocolEvent (part ["sub"])
      _ <- muxPush child fresh
      drainChild >>= (`shouldBe` [Nothing]) . map eventSeq

  describe "muxForward" $ do
    let owner native seen = \_ -> do
          ch <- newChannel "marker" :: IO (StreamChannel Text)
          pure
            (baseTransformer "owner")
              { stNative = native
              , stInit = pure (Map.singleton "marker" (Projection ch))
              , stProcess = \_ -> modifyIORef' seen (+ 1) >> pure True
              }
        forwarded native = do
          seen <- newIORef (0 :: Int)
          mux <- newStreamMux (Namespace []) [owner native seen]
          _ <- channelSubscribe (muxLog mux)
          muxForward mux "marker" (Aeson.String "x")
          evs <- channelDrain (muxLog mux)
          n <- readIORef seen
          pure (evs, n)
    it "forwards a native channel under its own name" $ do
      (evs, _) <- forwarded True
      map (eventMethodName . eventMethod) evs `shouldBe` ["marker"]
      map eventSeq evs `shouldBe` [Just 1]
      map eventData evs `shouldBe` [EventRaw (Aeson.String "x")]
    it "forwards any other channel under custom:<name>" $ do
      (evs, _) <- forwarded False
      map (eventMethodName . eventMethod) evs `shouldBe` ["custom:marker"]
    it "does not show a forward to the transformer that made it" $ do
      (evs, n) <- forwarded True
      length evs `shouldBe` 1
      n `shouldBe` 0

  describe "muxRequestedModes" $ do
    let modes name ms = \_ -> pure (baseTransformer name) {stModes = ms}
        defaults =
          [ modes "values" [StreamValues]
          , modes "messages" [StreamMessages]
          , modes "lifecycle" [StreamTasks]
          , modes "subgraphs" [StreamTasks]
          ]
    it "requests values, messages and tasks for the default set" $ do
      mux <- newStreamMux (Namespace []) defaults
      muxRequestedModes mux `shouldBe` [StreamValues, StreamMessages, StreamTasks]
    it "adds custom and tools when their transformers are registered" $ do
      mux <-
        newStreamMux
          (Namespace [])
          (defaults <> [modes "custom" [StreamCustom], modes "tool_calls" [StreamTools]])
      muxRequestedModes mux
        `shouldBe` [StreamValues, StreamMessages, StreamTasks, StreamCustom, StreamTools]
    it "requests nothing when no transformer is registered" $ do
      mux <- newStreamMux (Namespace []) []
      muxRequestedModes mux `shouldBe` []

  describe "muxClose and muxFail" $ do
    let isClosed ChannelClosed = True
        isClosed _ = False
        owning name key = \_ -> do
          ch <- newChannel key :: IO (StreamChannel Text)
          pure (baseTransformer name) {stInit = pure (Map.singleton key (Projection ch))}
    it "a failing finalizer does not stop the cleanup" $ do
      calls <- newIORef ([] :: [Text])
      let broken _ =
            pure (baseTransformer "broken") {stFinalize = modifyIORef' calls (<> ["broken"]) >> throwIO (ErrorCall "finalize broke")}
          second _ = do
            ch <- newChannel "second" :: IO (StreamChannel Text)
            pure
              (baseTransformer "second")
                { stInit = pure (Map.singleton "second" (Projection ch))
                , stFinalize = modifyIORef' calls (<> ["second"])
                }
      mux <- newStreamMux (Namespace []) [broken, second]
      Just (Projection pch) <- pure (Map.lookup "second" (muxProjections mux))
      _ <- channelSubscribe pch
      _ <- channelSubscribe (muxLog mux)
      r <- try (muxClose mux)
      case r of
        Left (ErrorCall m) -> m `shouldBe` "finalize broke"
        Right () -> expectationFailure "expected the finalizer error"
      readIORef calls >>= (`shouldBe` ["broken", "second"])
      channelState pch >>= (\s -> isClosed s `shouldBe` True)
      channelState (muxLog mux) >>= (\s -> isClosed s `shouldBe` True)
    it "a failing fail hook does not stop the others" $ do
      calls <- newIORef ([] :: [Text])
      let hook name broke _ =
            pure (baseTransformer name)
              { stFail = \_ -> do
                  modifyIORef' calls (<> [name])
                  when broke (throwIO (ErrorCall "hook broke"))
              }
      mux <- newStreamMux (Namespace []) [hook "a" True, hook "b" False]
      muxFail mux (toException (ErrorCall "boom"))
      readIORef calls >>= (`shouldBe` ["a", "b"])
    it "a failed channel raises its error to the consumer after the queued items" $ do
      mux <- newStreamMux (Namespace []) [owning "a" "values"]
      Just (Projection pch) <- pure (Map.lookup "values" (muxProjections mux))
      pull <- channelSubscribe pch
      muxFail mux (toException (ErrorCall "late error"))
      r <- try pull
      case r of
        Left (ErrorCall m) -> m `shouldBe` "late error"
        Right _ -> expectationFailure "expected the channel error"

  describe "muxMakeChild" $ do
    it "gives the child fresh transformers at the deeper scope, the root's pump and no sequence numbers" $ do
      built <- newIORef ([] :: [[Text]])
      pumped <- newIORef (0 :: Int)
      let factory ns = do
            modifyIORef' built (<> [namespaceSegments ns])
            pure (baseTransformer "t")
          part = StreamPart (Namespace ["sub"]) (PayloadValues Aeson.Null [])
      root <- newStreamMux (Namespace []) [factory]
      muxSetPump root (modifyIORef' pumped (+ 1) >> pure True)
      child <- muxMakeChild root (Namespace ["sub"])
      readIORef built >>= (`shouldBe` [[], ["sub"]])
      muxScope child `shouldBe` Namespace ["sub"]
      muxIsRoot child `shouldBe` False
      map stName (muxTransformers child) `shouldBe` ["t"]
      muxPump child >>= (`shouldBe` True)
      readIORef pumped >>= (`shouldBe` 1)
      _ <- channelSubscribe (muxLog child)
      ev <- convertToProtocolEvent part
      _ <- muxPush child ev
      channelDrain (muxLog child) >>= (`shouldBe` [Nothing]) . map eventSeq
    it "fails with ChildMuxNeedsFactories for a mux built from transformer values" $ do
      root <- newStreamMuxFromTransformers (Namespace []) [baseTransformer "t"]
      r <- try (muxMakeChild root (Namespace ["sub"]))
      case r of
        Left e -> e `shouldBe` ChildMuxNeedsFactories
        Right _ -> expectationFailure "expected ChildMuxNeedsFactories"

  describe "Projection" $ do
    it "recovers its channel at the right item type only" $ do
      ch <- newChannel "marker" :: IO (StreamChannel Text)
      let p = Projection ch
      projectionName p `shouldBe` "marker"
      fmap channelName (projectionChannel p :: Maybe (StreamChannel Text)) `shouldBe` Just "marker"
      fmap channelName (projectionChannel p :: Maybe (StreamChannel Int)) `shouldBe` Nothing