-- | Tests for the iterator helpers: the tee of 'tee', and the batch cut of
-- 'batchIterate' and the batching of a stream by 'batchStream'.
module LangChain.Core.Runnables.IterSpec (spec) where

import Data.IORef (newIORef, readIORef, writeIORef)
import LangChain.Core.Runnables.Config (Error (..))
import LangChain.Core.Runnables.Iter
  ( batchIterate
  , batchStream
  , closeTee
  , peer
  , streamOfList
  , Stream
  , streamNext
  , tee
  , teeSourceOfList
  , TeeSource (..)
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Read every item of a stream, in order.
readAll :: Stream a -> IO [a]
readAll stream = do
  item <- streamNext stream
  case item of
    Nothing -> pure []
    Just x -> do
      rest <- readAll stream
      pure (x : rest)

-- | A closeable source over a list, with a custom close action.
teeSourceWithClose :: [a] -> IO () -> IO (TeeSource a)
teeSourceWithClose xs close = do
  ref <- newIORef xs
  pure TeeSource
    { teeSourceNext = do
        remaining <- readIORef ref
        case remaining of
          [] -> pure Nothing
          (y : ys) -> do
            writeIORef ref ys
            pure (Just y)
      , teeSourceClose = close
    }

spec :: Spec
spec = describe "the iterator helpers" $ do
  describe "batchIterate" $ do
    it "batches five items by two" $
      batchIterate (Just 2) ([1, 2, 3, 4, 5] :: [Int]) `shouldBe` Right [[1, 2], [3, 4], [5]]
    it "gives one batch when the size is absent" $
      batchIterate (Nothing :: Maybe Int) ([1, 2, 3] :: [Int]) `shouldBe` Right [[1, 2, 3]]
    it "gives no batch when the size is absent and the list is empty" $
      batchIterate (Nothing :: Maybe Int) ([] :: [Int]) `shouldBe` Right []
    it "refuses a size of zero" $
      batchIterate (Just 0) ([1, 2, 3] :: [Int])
        `shouldBe` Left (Error "Batch size must be a positive integer, got 0.")
    it "refuses a negative size" $
      batchIterate (Just (-1)) ([1, 2, 3] :: [Int])
        `shouldBe` Left (Error "Batch size must be a positive integer, got -1.")
    it "gives no batch when the size is positive and the list is empty" $
      batchIterate (Just 2) ([] :: [Int]) `shouldBe` Right []
    it "gives one batch when the list is shorter than the size" $
      batchIterate (Just 3) ([1, 2] :: [Int]) `shouldBe` Right [[1, 2]]
  describe "batchStream" $ do
    it "batches a stream by two" $ do
      stream <- streamOfList ([1, 2, 3, 4, 5] :: [Int])
      batches <- readAll (batchStream (Just 2) stream)
      batches `shouldBe` [[1, 2], [3, 4], [5]]
    it "gives one batch when the size is absent" $ do
      stream <- streamOfList ([1, 2, 3] :: [Int])
      batches <- readAll (batchStream (Nothing :: Maybe Int) stream)
      batches `shouldBe` [[1, 2, 3]]
    it "gives no batch when the stream is empty" $ do
      stream <- streamOfList ([] :: [Int])
      batches <- readAll (batchStream (Nothing :: Maybe Int) stream)
      batches `shouldBe` []
  describe "tee" $ do
    it "gives two peers of [1, 2, 3] the same 1, 2, 3 when the first is read first" $ do
      source <- teeSourceOfList ([1, 2, 3] :: [Int])
      tee' <- tee 2 source
      let p1 = peer tee' 0
          p2 = peer tee' 1
      first <- readAll p1
      second <- readAll p2
      first `shouldBe` [1, 2, 3]
      second `shouldBe` [1, 2, 3]
    it "gives the same items to three peers in an interleaved read order" $ do
      source <- teeSourceOfList ([1, 2, 3] :: [Int])
      tee' <- tee 3 source
      let p1 = peer tee' 0
          p2 = peer tee' 1
          p3 = peer tee' 2
      first <- readAll p1
      third <- readAll p3
      second <- readAll p2
      first `shouldBe` [1, 2, 3]
      second `shouldBe` [1, 2, 3]
      third `shouldBe` [1, 2, 3]
    it "closes the source when the last peer is exhausted" $ do
      closed <- newIORef False
      source <- teeSourceWithClose ([1, 2, 3] :: [Int]) (writeIORef closed True)
      tee' <- tee 2 source
      let p1 = peer tee' 0
          p2 = peer tee' 1
      _ <- readAll p1
      _ <- readAll p2
      isClosed <- readIORef closed
      isClosed `shouldBe` True
    it "closes the source when the tee is closed" $ do
      closed <- newIORef False
      source <- teeSourceWithClose ([1, 2, 3] :: [Int]) (writeIORef closed True)
      tee' <- tee 2 source
      closeTee tee'
      isClosed <- readIORef closed
      isClosed `shouldBe` True
