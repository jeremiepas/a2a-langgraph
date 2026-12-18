module LangGraph.Pregel.CallSpec (spec) where

import Control.Exception (displayException, try)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isInfixOf)
import LangGraph.Pregel.Call
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

int :: Int -> Aeson.Value
int = Aeson.toJSON

-- | A task doubling its input.
double :: Task
double = mkTask "double" $ \v -> pure (case v of Aeson.Number n -> Aeson.Number (n * 2); _ -> v)

spec :: Spec
spec = describe "LangGraph.Pregel.Call" $ do
  it "a task is called, its future awaited and the configured name reported" $ do
    names <- newIORef []
    let stub c = do
          modifyIORef names (taskIdentifier (callTask c) :)
          newFuture (taskBody (callTask c) (callInput c))
        named = double {taskOpts = taskOptions {taskName = Just "custom_double"}}
    future <- call (Just stub) named (int 4)
    awaitFuture future >>= (`shouldBe` int 8)
    readIORef names >>= (`shouldBe` ["custom_double"])

  it "the label is the identifier when no name is given" $
    taskIdentifier double `shouldBe` "double"

  it "calling outside a graph fails" $ do
    r <- try (call Nothing double (int 1))
    case r of
      Left CallOutsideGraph -> pure ()
      Right _ -> fail "expected CallOutsideGraph"

  it "callTaskWith returns a future over the injected call" $ do
    future <- callTaskWith (Just (\c -> newFuture (taskBody (callTask c) (callInput c)))) double (int 5)
    awaitFuture future >>= (`shouldBe` int 10)

  it "a falsy result is saved and reused" $ do
    let falsy = [Aeson.Bool False, int 0, Aeson.toJSON ([] :: [Int])]
    mapM_
      ( \v -> do
          written <- newIORef []
          let sink ws = modifyIORef written (++ ws)
          r <- runTaskWriting sink (mkTask "falsy" (const (pure v))) (int 1)
          r `shouldBe` v
          readIORef written >>= (`shouldBe` [(returnChannel, v)])
      )
      falsy

  it "a task interrupted by a resume runs once" $ do
    counter <- newIORef (0 :: Int)
    store <- newIORef []
    let counted = mkTask "double" $ \v -> do
          modifyIORef counter (+ 1)
          taskBody double v
        -- One invocation of the run: it reaches every input, and the saved
        -- writes of an input are looked up under its identity.
        runInput i = do
          saved <- maybe [] id . lookup i <$> readIORef store
          runTaskReusing saved (\ws -> modifyIORef store (\s -> (i, ws) : filter ((/= i) . fst) s)) counted (int i)
        invocation = mapM runInput [1, 2, 3]
    first <- invocation
    second <- invocation
    first `shouldBe` [int 2, int 4, int 6]
    second `shouldBe` first
    readIORef counter >>= (`shouldBe` 3)

  it "a saved falsy write is reused without calling the body" $ do
    counter <- newIORef (0 :: Int)
    let body = mkTask "t" (\v -> modifyIORef counter (+ 1) >> pure v)
    r <- runTaskReusing [(returnChannel, Aeson.Bool False)] (const (pure ())) body (int 1)
    r `shouldBe` Aeson.Bool False
    readIORef counter >>= (`shouldBe` 0)

  it "callTaskWith with no implementation fails with the documented error" $ do
    r <- try (callTaskWith Nothing double (int 1))
    case r of
      Left e -> displayException (e :: CallError) `shouldSatisfy` ("outside an entrypoint or a graph" `isInfixOf`)
      Right _ -> fail "expected CallError"
