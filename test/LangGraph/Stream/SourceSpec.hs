module LangGraph.Stream.SourceSpec (spec) where

import Control.Exception (ErrorCall, try)
import LangGraph.Stream.Source (Stream, streamNext, streamOfList, streamTee)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Read a stream until its end.
drain :: Stream a -> IO [a]
drain s = do
  next <- streamNext s
  case next of
    Nothing -> pure []
    Just x -> (x :) <$> drain s

spec :: Spec
spec = describe "LangGraph.Stream.Source" $ do
  it "reads a list stream to Nothing and stays ended" $ do
    s <- streamOfList [1, 2 :: Int]
    a <- streamNext s
    b <- streamNext s
    c <- streamNext s
    d <- streamNext s
    (a, b, c, d) `shouldBe` (Just 1, Just 2, Nothing, Nothing)

  it "gives every tee branch every item and ends both" $ do
    s <- streamOfList [0, 1, 2 :: Int]
    branches <- streamTee 2 s
    case branches of
      [x, y] -> do
        firstX <- streamNext x
        restY <- drain y
        restX <- drain x
        endY <- streamNext y
        endX <- streamNext x
        firstX `shouldBe` Just 0
        restY `shouldBe` [0, 1, 2]
        restX `shouldBe` [1, 2]
        (endX, endY) `shouldBe` (Nothing, Nothing)
      _ -> fail "expected two branches"

  it "refuses fewer than one branch" $ do
    s <- streamOfList [1 :: Int]
    r <- try (streamTee 0 s) :: IO (Either ErrorCall [Stream Int])
    either (const True) (const False) r `shouldBe` True
