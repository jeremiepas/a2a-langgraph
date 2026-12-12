-- | Tests for the branch and router layers.
module LangChain.Core.Runnables.BranchRouterSpec (spec) where

import Data.Aeson (Value (..))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import LangChain.Core.Runnables.Base
  (Runnable (..), ValueRunnable, fromFunction, invoke, toValue)
import LangChain.Core.Runnables.Branch (branchCase, branchDefault, runnableBranch)
import LangChain.Core.Runnables.Config (Error (..), defaultRunnableConfig)
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Wrap an integer predicate as a value runnable.
cond :: (Int -> Bool) -> ValueRunnable
cond f = toValue (fromFunction f :: Runnable Int Bool ())

-- | Wrap an integer function as a value runnable.
body :: (Int -> Int) -> ValueRunnable
body f = toValue (fromFunction f :: Runnable Int Int ())

-- | A function that counts its calls in the given reference.
counting :: IORef Int -> (a -> b) -> a -> b
counting ref f x = unsafePerformIO (modifyIORef' ref (+ 1)) `seq` f x

-- | Run a branch on an integer.
runBranch :: ValueRunnable -> Int -> Either Error Value
runBranch r x = invoke r defaultRunnableConfig (Number (fromIntegral x))

-- | The tests of the branch and router layers.
spec :: Spec
spec = describe "runnableBranch" $ do
  let branch =
        runnableBranch
          [ branchCase (cond (> 100)) (body (* 10))
          , branchCase (cond (\x -> x > 0 && x < 5)) (body (+ 1))
          , branchCase (cond (> 5)) (body (* 10))
          , branchDefault (body (subtract 1))
          ]
  it "branches 1 to 2, 10 to 100 and 0 to -1" $
    case branch of
      Left err -> fail (show err)
      Right r ->
        map (runBranch r) [1, 10, 0]
          `shouldBe` map (Right . Number) [2, 100, -1]
  it "calls the first condition once and stops before the second" $ do
    condCalls <- newIORef 0
    bodyCalls <- newIORef 0
    let c = cond (counting condCalls (const True))
        b = body (counting bodyCalls (+ 1))
    case runnableBranch [branchCase c b, branchCase c b, branchDefault (body id)] of
      Left err -> fail (show err)
      Right r -> runBranch r 1 `shouldBe` Right (Number 2)
    readIORef condCalls >>= (`shouldBe` 1)
    readIORef bodyCalls >>= (`shouldBe` 1)
  it "propagates x is too large from the selected body" $ do
    let tooLarge =
          Runnable
            { run = Nothing
            , step = \_ _ -> Left (Error "x is too large")
            , stream = Nothing
            , customBatch = Nothing
            } :: ValueRunnable
    case runnableBranch [branchCase (cond (> 100)) tooLarge, branchDefault (body id)] of
      Left err -> fail (show err)
      Right r -> do
        runBranch r 1000 `shouldBe` Left (Error "x is too large")
        runBranch r 1 `shouldBe` Right (Number 1)
  it "refuses one condition and one body with RunnableBranch requires at least two branches" $
    case runnableBranch [branchCase (cond (> 0)) (body id)] of
      Left err -> err `shouldBe` Error "RunnableBranch requires at least two branches"
      Right _ -> fail "expected a failure"
  it "coerces conditions and bodies from runnables and callables" $
    case runnableBranch
      [ branchCase ((> 0) :: Int -> Bool) ((+ 1) :: Int -> Int)
      , branchDefault (fromFunction (subtract 1) :: Runnable Int Int ())
      ] of
      Left err -> fail (show err)
      Right r -> map (runBranch r) [1, 0] `shouldBe` map (Right . Number) [2, -1]
