module LangGraph.Stream.RunSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map as Map
import LangGraph.Stream.Channel
  ( ChannelRead (..)
  , channelPending
  , channelSubscribe
  )
import LangGraph.Stream.Mux (muxRequestedModes)
import LangGraph.Stream.Run
import LangGraph.Stream.Source (Stream (..))
import LangGraph.Stream.Transformers (valuesTransformer)
import LangGraph.Stream.Types
  ( Namespace (..)
  , PartPayload (..)
  , ProtocolEvent (..)
  , StreamPart (..)
  )
import LangGraph.Types (StreamMode (..))
import Test.Hspec (Spec, describe, it, shouldBe)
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

  describe "runExtensions" $ do
    it "holds the projections of the registered transformers" $ do
      (_, source) <- countingSource 0
      run <- newRunStream (Namespace []) [valuesTransformer] source
      Map.keys (runExtensions run) `shouldBe` ["values"]
      muxRequestedModes (runMux run) `shouldBe` [StreamValues]
