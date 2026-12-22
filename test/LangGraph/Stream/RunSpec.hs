module LangGraph.Stream.RunSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Stream.Channel
  ( ChannelRead (..)
  , StreamChannel
  , channelName
  , channelPending
  , channelPush
  , channelSubscribe
  , newChannel
  )
import LangGraph.Stream.Mux
  ( Projection (..)
  , StreamMux
  , StreamTransformer (..)
  , TransformerFactory
  , baseTransformer
  , muxRequestedModes
  , projectionChannel
  )
import LangGraph.Stream.Run
import LangGraph.Stream.Source (Stream (..), streamOfList)
import LangGraph.Stream.Transformers (MessageStream, messagesTransformer, valuesTransformer)
import LangGraph.Stream.Types
  ( EventData (..)
  , Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  )
import LangGraph.Types (Interrupt (..), StreamMode (..), Value)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import qualified Data.Aeson as Aeson

-- | A source of @n@ root values parts that counts every read, the end included.
countingSource :: Int -> IO (IORef Int, Stream StreamPart)
countingSource n = do
  reads' <- newIORef 0
  remaining <- newIORef n
  let next = do
        modifyIORef' reads' (+ 1)
        left <- readIORef remaining
        if left <= 0
          then pure Nothing
          else do
            modifyIORef' remaining (subtract 1)
            pure (Just (StreamPart (Namespace []) (PayloadValues Aeson.Null [])))
  pure (reads', Stream next)

spec :: Spec
spec = describe "LangGraph.Stream.Run" $ do
  describe "newRunStream" $ do
    it "pulls nothing before the caller reads" $ do
      (reads', source) <- countingSource 3
      _ <- newRunStream (Namespace []) [valuesTransformer] source
      readIORef reads' >>= (`shouldBe` 0)

    it "pulls at most one part per read" $ do
      (reads', source) <- countingSource 3
      run <- newRunStream (Namespace []) [valuesTransformer] source
      r1 <- runPull run
      n1 <- readIORef reads'
      r2 <- runPull run
      n2 <- readIORef reads'
      (r1, n1, r2, n2) `shouldBe` (True, 1, True, 2)

    it "routes a pulled part to the numbered main log" $ do
      (_, source) <- countingSource 2
      run <- newRunStream (Namespace []) [valuesTransformer] source
      pull <- channelSubscribe (runEvents run)
      _ <- runPull run
      first <- pull
      _ <- runPull run
      second <- pull
      let seqOf r = case r of
            ChannelItem ev -> eventSeq ev
            _ -> Nothing
      (seqOf first, seqOf second) `shouldBe` (Just 1, Just 2)
      channelPending (runEvents run) >>= (`shouldBe` 0)

    it "ends the log at the end of the source and stays ended" $ do
      (_, source) <- countingSource 1
      run <- newRunStream (Namespace []) [valuesTransformer] source
      pull <- channelSubscribe (runEvents run)
      rs <- sequence [runPull run, runPull run, runPull run]
      _ <- pull
      end <- pull
      (rs, end) `shouldBe` ([True, False, False], ChannelEnded)

    it "re-raises a source error on every later pull" $ do
      let source = Stream (throwIO (ErrorCall "boom"))
      run <- newRunStream (Namespace []) [valuesTransformer] source
      r1 <- try (runPull run)
      r2 <- try (runPull run)
      let msg r = case r of
            Left (ErrorCall m) -> m
            Right _ -> "no error"
      (msg r1, msg r2) `shouldBe` ("boom", "boom")

  describe "runOutput, runInterrupted and runInterrupts" $ do
    let valuesPart ns v ints = StreamPart (Namespace ns) (PayloadValues v ints)
        listSource parts = do
          ref <- newIORef parts
          pure . Stream $ do
            left <- readIORef ref
            case left of
              [] -> pure Nothing
              (p : ps) -> modifyIORef' ref (const ps) >> pure (Just p)
        pause = Interrupt (Aeson.String "pause") Nothing Nothing

    it "output drives the run to the last values state" $ do
      source <-
        listSource
          [ valuesPart [] (Aeson.object ["value" Aeson..= ("xA" :: String)]) []
          , valuesPart [] (Aeson.object ["value" Aeson..= ("xAB" :: String)]) []
          ]
      run <- newRunStream (Namespace []) [valuesTransformer] source
      out <- runOutput run
      out `shouldBe` Just (Aeson.object ["value" Aeson..= ("xAB" :: String)])

    it "output works without the values projection" $ do
      source <- listSource [valuesPart [] (Aeson.object ["v" Aeson..= ("final" :: String)]) []]
      run <- newRunStream (Namespace []) [messagesTransformer] source
      out <- runOutput run
      (out, Map.member "values" (runExtensions run))
        `shouldBe` (Just (Aeson.object ["v" Aeson..= ("final" :: String)]), False)

    it "ignores values parts of a subgraph" $ do
      source <-
        listSource
          [ valuesPart [] (Aeson.String "root") []
          , valuesPart ["sub:1"] (Aeson.String "child") [pause]
          ]
      run <- newRunStream (Namespace []) [valuesTransformer] source
      out <- runOutput run
      flag <- runInterrupted run
      (out, flag) `shouldBe` (Just (Aeson.String "root"), False)

    it "lists the interrupts of the run" $ do
      source <-
        listSource
          [ valuesPart [] (Aeson.String "s") [pause]
          , valuesPart [] (Aeson.String "t") []
          ]
      run <- newRunStream (Namespace []) [valuesTransformer] source
      flag <- runInterrupted run
      ints <- runInterrupts run
      (flag, ints) `shouldBe` (True, [pause])

    it "re-raises the run error from every result" $ do
      let source = Stream (throwIO (ErrorCall "boom"))
      run <- newRunStream (Namespace []) [valuesTransformer] source
      r1 <- try (runOutput run)
      r2 <- try (runInterrupted run)
      r3 <- try (runInterrupts run)
      let msg :: Either ErrorCall a -> String
          msg r = case r of
            Left (ErrorCall m) -> m
            Right _ -> "no error"
      (msg r1, msg r2, msg r3) `shouldBe` ("boom", "boom", "boom")

  describe "lookupProjection" $ do
    let markerTransformer :: TransformerFactory StreamMux
        markerTransformer _ = do
          ch <- newChannel "marker" :: IO (StreamChannel Text)
          pure
            (baseTransformer "marker")
              { stModes = [StreamValues]
              , stNative = True
              , stInit = pure (Map.singleton "marker" (Projection ch))
              , stProcess = \ev -> do
                  case eventData ev of
                    EventPart (PayloadValues {}) -> channelPush ch "saw_values"
                    _ -> pure ()
                  pure True
              }
        oneValues = do
          ref <- newIORef [StreamPart (Namespace []) (PayloadValues Aeson.Null [])]
          pure . Stream $ do
            left <- readIORef ref
            case left of
              [] -> pure Nothing
              (p : ps) -> modifyIORef' ref (const ps) >> pure (Just p)

    it "resolves a contributed marker to the channel of the extension entry" $ do
      source <- oneValues
      run <- newRunStream (Namespace []) [markerTransformer] source
      ch <- lookupProjection "marker" run :: IO (StreamChannel Text)
      pull <- channelSubscribe ch
      _ <- runPull run
      item <- pull
      let viaExtension = Map.lookup "marker" (runExtensions run) >>= projectionChannel
      (item, fmap channelName (viaExtension :: Maybe (StreamChannel Text)))
        `shouldBe` (ChannelItem "saw_values", Just "marker")

    it "names the missing projection and lists the registered ones" $ do
      (_, source) <- countingSource 0
      run <- newRunStream (Namespace []) [messagesTransformer] source
      r <- try (lookupProjection "marker" run :: IO (StreamChannel Text))
      case r of
        Left (MissingProjection name registered) ->
          (name, "messages" `elem` registered) `shouldBe` ("marker", True)
        _ -> expectationFailure "expected MissingProjection"

    it "refuses a projection of another item type" $ do
      source <- oneValues
      run <- newRunStream (Namespace []) [markerTransformer] source
      r <- try (lookupProjection "marker" run :: IO (StreamChannel Int))
      case r of
        Left (ProjectionTypeMismatch name) -> name `shouldBe` "marker"
        _ -> expectationFailure "expected ProjectionTypeMismatch"

  describe "interleave" $ do
    -- A transformer with the text projections alpha and beta that pushes the
    -- next item of the script on every values part.
    let scripted :: [(Text, Text)] -> TransformerFactory StreamMux
        scripted script _ = do
          a <- newChannel "alpha" :: IO (StreamChannel Text)
          b <- newChannel "beta" :: IO (StreamChannel Text)
          left <- newIORef script
          pure
            (baseTransformer "scripted")
              { stModes = [StreamValues]
              , stInit = pure (Map.fromList [("alpha", Projection a), ("beta", Projection b)])
              , stProcess = \_ -> do
                  todo <- readIORef left
                  case todo of
                    ((name, x) : rest) -> do
                      modifyIORef' left (const rest)
                      channelPush (if name == "alpha" then a else b) x
                    [] -> pure ()
                  pure True
              }
        drainStream :: Stream x -> IO [x]
        drainStream (Stream next) = go
          where
            go = next >>= maybe (pure []) (\x -> (x :) <$> go)
        nValues :: Int -> IO (Stream StreamPart)
        nValues n = do
          ref <- newIORef (replicate n (StreamPart (Namespace []) (PayloadValues Aeson.Null [])))
          pure . Stream $ do
            left <- readIORef ref
            case left of
              [] -> pure Nothing
              (p : ps) -> modifyIORef' ref (const ps) >> pure (Just p)

    it "arrival order, not round robin" $ do
      source <- nValues 5
      run <- newRunStream (Namespace []) [scripted [("alpha", "a1"), ("alpha", "a2"), ("beta", "b1"), ("alpha", "a3"), ("beta", "b2")]] source
      s <- interleave ["alpha", "beta"] run
      items <- drainStream s
      (items :: [(Text, Text)])
        `shouldBe` [("alpha", "a1"), ("alpha", "a2"), ("beta", "b1"), ("alpha", "a3"), ("beta", "b2")]

    it "an unknown projection fails" $ do
      source <- nValues 1
      run <- newRunStream (Namespace []) [scripted []] source
      r <- try (interleave ["alpha", "does_not_exist"] run :: IO (Stream (Text, Text)))
      case r of
        Left (MissingProjection name _) -> name `shouldBe` "does_not_exist"
        _ -> expectationFailure "expected MissingProjection"

    it "refuses projections of another item type" $ do
      source <- nValues 1
      run <- newRunStream (Namespace []) [valuesTransformer, messagesTransformer, scripted []] source
      r1 <- try (interleave ["values", "messages"] run :: IO (Stream (Text, Text)))
      r2 <- try (interleave ["alpha", "values"] run :: IO (Stream (Text, Text)))
      let kind r = case r of
            Left (ProjectionTypeMismatch n) -> Just n
            _ -> Nothing
      (kind r1, kind r2) `shouldBe` (Just "values", Just "values")

    it "releases both subscriptions when it ends" $ do
      source <- nValues 2
      run <- newRunStream (Namespace []) [scripted [("alpha", "a1"), ("beta", "b1")]] source
      s <- interleave ["alpha", "beta"] run :: IO (Stream (Text, Text))
      _ <- drainStream s
      alpha <- lookupProjection "alpha" run :: IO (StreamChannel Text)
      beta <- lookupProjection "beta" run :: IO (StreamChannel Text)
      _ <- channelSubscribe alpha
      _ <- channelSubscribe beta
      pure ()

    it "yields the available items before the error of a failed run" $ do
      ref <- newIORef (0 :: Int)
      let source = Stream $ do
            n <- readIORef ref
            modifyIORef' ref (+ 1)
            if n < 2
              then pure (Just (StreamPart (Namespace []) (PayloadValues Aeson.Null [])))
              else throwIO (ErrorCall "late error")
      run <- newRunStream (Namespace []) [scripted [("alpha", "a1"), ("beta", "b1")]] source
      Stream next <- interleave ["alpha", "beta"] run
      i1 <- next
      i2 <- next
      r <- try next
      let msg = case r of
            Left (ErrorCall m) -> m
            Right _ -> "no error"
      (i1, i2, msg) `shouldBe` (Just ("alpha", "a1" :: Text), Just ("beta", "b1"), "late error")

  describe "runAbort and withRunStream" $ do
    it "abort is idempotent, closes the source and ends the raw log" $ do
      closes <- newIORef (0 :: Int)
      (_, source) <- countingSource 3
      run <- newRunStreamClosing (Namespace []) [valuesTransformer] (modifyIORef' closes (+ 1)) source
      pull <- channelSubscribe (runEvents run)
      runAbort run
      runAbort run
      end <- pull
      more <- runPull run
      n <- readIORef closes
      (end, more, n) `shouldBe` (ChannelEnded, False, 1)

    it "closes the multiplexer projections" $ do
      (_, source) <- countingSource 1
      run <- newRunStream (Namespace []) [valuesTransformer] source
      ch <- lookupProjection "values" run :: IO (StreamChannel Value)
      pull <- channelSubscribe ch
      runAbort run
      end <- pull
      end `shouldBe` ChannelEnded

    it "does not close the source of a run that already ended" $ do
      closes <- newIORef (0 :: Int)
      (_, source) <- countingSource 1
      run <- newRunStreamClosing (Namespace []) [valuesTransformer] (modifyIORef' closes (+ 1)) source
      _ <- runOutput run
      runAbort run
      readIORef closes >>= (`shouldBe` 0)

    it "leaving the scope aborts the run, even on an exception" $ do
      closes <- newIORef (0 :: Int)
      (_, source) <- countingSource 3
      run <- newRunStreamClosing (Namespace []) [valuesTransformer] (modifyIORef' closes (+ 1)) source
      r <- try (withRunStream (pure run) (\_ -> throwIO (ErrorCall "inside")))
      pull <- channelSubscribe (runEvents run)
      end <- pull
      n <- readIORef closes
      (either (\(ErrorCall m) -> m) (const "no error") r, end, n)
        `shouldBe` ("inside", ChannelEnded, 1)

    it "an unsubscribed values or messages projection holds nothing after the output" $ do
      source <-
        streamOfList
          [ StreamPart (Namespace []) (PayloadValues Aeson.Null [])
          , StreamPart (Namespace []) (PayloadValues (Aeson.String "end") [])
          ]
      run <- newRunStream (Namespace []) [valuesTransformer, messagesTransformer] source
      out <- runOutput run
      vals <- lookupProjection "values" run :: IO (StreamChannel Value)
      msgs <- lookupProjection "messages" run :: IO (StreamChannel MessageStream)
      pending <- sequence [channelPending vals, channelPending msgs]
      -- No subscriber exists, so both can still be subscribed.
      _ <- channelSubscribe vals
      _ <- channelSubscribe msgs
      (out, pending) `shouldBe` (Just (Aeson.String "end"), [0, 0])

  describe "the consumer's pace" $ do
    let stringParts xs = streamOfList [StreamPart (Namespace []) (PayloadValues (Aeson.String x) []) | x <- xs]

    it "the raw log holds no item after each read" $ do
      source <- stringParts ["a", "b", "c"]
      run <- newRunStream (Namespace []) [valuesTransformer] source
      pull <- channelSubscribe (runEvents run)
      let step = do
            _ <- runPull run
            _ <- pull
            channelPending (runEvents run)
      pendings <- sequence [step, step, step]
      pendings `shouldBe` [0, 0, 0]

    it "an unsubscribed projection never grows while the run is driven" $ do
      source <- stringParts ["a", "b", "c"]
      run <- newRunStream (Namespace []) [valuesTransformer, messagesTransformer] source
      vals <- lookupProjection "values" run :: IO (StreamChannel Value)
      msgs <- lookupProjection "messages" run :: IO (StreamChannel MessageStream)
      let step = do
            _ <- runPull run
            sequence [channelPending vals, channelPending msgs]
      pendings <- sequence [step, step, step]
      pendings `shouldBe` replicate 3 [0, 0]

    it "a push before subscription is dropped" $ do
      ch <- newChannel "early" :: IO (StreamChannel Int)
      channelPush ch 1
      channelPush ch 2
      pull <- channelSubscribe ch
      channelPush ch 3
      item <- pull
      pending <- channelPending ch
      (item, pending) `shouldBe` (ChannelItem 3, 0)

    it "two consumers at different speeds keep the slower one's backlog until abort" $ do
      source <- stringParts ["a", "b", "c"]
      run <- newRunStream (Namespace []) [valuesTransformer] source
      vals <- lookupProjection "values" run :: IO (StreamChannel Value)
      slow <- channelSubscribe vals
      fast <- channelSubscribe (runEvents run)
      let advance = runPull run *> fast
      _ <- advance
      _ <- advance
      _ <- advance
      backlog <- channelPending vals
      fastPending <- channelPending (runEvents run)
      first <- slow
      second <- slow
      runAbort run
      (backlog, fastPending, first, second)
        `shouldBe` (3, 0, ChannelItem (Aeson.String "a"), ChannelItem (Aeson.String "b"))

  describe "runExtensions" $ do
    it "holds the projections of the registered transformers" $ do
      (_, source) <- countingSource 0
      run <- newRunStream (Namespace []) [valuesTransformer] source
      Map.keys (runExtensions run) `shouldBe` ["values"]
      muxRequestedModes (runMux run) `shouldBe` [StreamValues]
