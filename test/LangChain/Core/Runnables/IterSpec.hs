-- | Tests for the iterator helpers: the batch cut of 'batchIterate' and the
-- batching of a stream by 'batchStream'.
module LangChain.Core.Runnables.IterSpec (spec) where

import LangChain.Core.Runnables.Config (Error (..))
import LangChain.Core.Runnables.Iter
  ( batchIterate
  , batchStream
  , streamOfList
  , Stream
  , streamNext
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Read every batch of a stream, in order.
readAll :: Stream [a] -> IO [[a]]
readAll stream = do
  batch <- streamNext stream
  case batch of
    Nothing -> pure []
    Just b -> do
      rest <- readAll stream
      pure (b : rest)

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
