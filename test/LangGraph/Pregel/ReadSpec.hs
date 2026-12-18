module LangGraph.Pregel.ReadSpec (spec) where

import Control.Exception (displayException, try)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import LangGraph.Pregel.Node (NodeChannels (..))
import LangGraph.Pregel.Read
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A read function over the state @a = 1@, @b = 2@.
state :: ReadFn
state _ names =
  pure (Map.filterWithKey (\k _ -> k `elem` names) (Map.fromList [("a", Aeson.toJSON (1 :: Int)), ("b", Aeson.toJSON (2 :: Int))]))

spec :: Spec
spec = describe "LangGraph.Pregel.Read" $ do
  it "a list selection returns a map and a single selection returns a value" $ do
    many <- readChannel (Just state) (channelRead (NodeMany ["a", "b"]))
    many `shouldBe` object ["a" .= (1 :: Int), "b" .= (2 :: Int)]
    single <- readChannel (Just state) (channelRead (NodeSingle "a"))
    single `shouldBe` Aeson.toJSON (1 :: Int)

  it "a mapper transforms the read value" $ do
    let inc (Aeson.Number n) = Aeson.Number (n + 1)
        inc v = v
    r <- readChannel (Just state) (channelRead (NodeSingle "a")) {readMapper = Just inc}
    r `shouldBe` Aeson.toJSON (2 :: Int)

  it "the fresh flag is passed to the read function" $ do
    seen <- newIORef False
    let fn fresh names = writeIORef seen fresh >> state fresh names
    _ <- readChannel (Just fn) (channelRead (NodeSingle "a")) {readFresh = True}
    readIORef seen >>= (`shouldBe` True)

  it "reading without a configured read function fails" $ do
    r <- try (readChannel Nothing (channelRead (NodeSingle "a")))
    case r of
      Left e -> displayException (e :: ReadNotConfigured) `shouldBe` "Not configured with a read function"
      Right _ -> fail "expected ReadNotConfigured"
