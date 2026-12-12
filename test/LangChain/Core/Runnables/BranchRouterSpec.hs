-- | Tests for the branch and router layers.
module LangChain.Core.Runnables.BranchRouterSpec (spec) where

import Control.Exception (try)
import Data.Aeson (Value (..), object, (.=))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import LangChain.Core.Runnables.Base
  ( BatchMode (..)
  , BatchResult (..)
  , Runnable (..)
  , ValueRunnable
  , batch
  , batchResults
  , fromFunction
  , invoke
  , toValue
  )
import LangChain.Core.Runnables.Branch (branchCase, branchDefault, runnableBranch)
import LangChain.Core.Runnables.Config (Error (..), defaultRunnableConfig)
import LangChain.Core.Runnables.Router (routerRunnable)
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
spec = do
  branchSpec
  routerSpec

-- | A routing map with a key and an input.
routed :: Text -> Value -> Value
routed k x = object ["key" .= k, "input" .= x]

-- | The tests of the router.
routerSpec :: Spec
routerSpec = describe "routerRunnable" $ do
  let router =
        routerRunnable
          [ ("add", body (+ 1))
          , ("square", body (\x -> x * x))
          ]
  it "routes key square with input 3 to the square runnable and returns 9" $
    invoke router defaultRunnableConfig (routed "square" (Number 3))
      `shouldBe` Right (Number 9)
  it "routes a math and an english element to their own chains and returns [4, 2]" $ do
    let math = toValue (fromFunction (const ("4" :: Text) :: Text -> Text) :: Runnable Text Text ())
        english = toValue (fromFunction (const ("2" :: Text) :: Text -> Text) :: Runnable Text Text ())
        r = routerRunnable [("math", math), ("english", english)]
    result <-
      batch
        r
        defaultRunnableConfig
        [routed "math" (String "2 + 2"), routed "english" (String "how many?")]
    result `shouldBe` Right [String "4", String "2"]
  it "refuses an unknown key with No runnable associated with key 'missing'" $
    invoke router defaultRunnableConfig (routed "missing" (Number 1))
      `shouldBe` Left (Error "No runnable associated with key 'missing'")
  it "refuses a batch with an unknown key before invoking any runnable" $ do
    calls <- newIORef 0
    let counted = body (counting calls (+ 1))
        r = routerRunnable [("add", counted)]
    outcome <-
      try (batch r defaultRunnableConfig [routed "add" (Number 1), routed "missing" (Number 1)])
    outcome `shouldBe` (Left (Error "No runnable associated with key 'missing'") :: Either Error (Either Error [Value]))
    readIORef calls >>= (`shouldBe` 0)
  it "returns a failed element in place under ReturnErrors" $ do
    results <-
      batchResults
        router
        defaultRunnableConfig
        ReturnErrors
        [routed "add" (Number 1), routed "add" (String "x")]
    case results of
      [BatchOk ok, BatchFailed _] -> ok `shouldBe` Number 2
      _ -> fail "expected one success then one failure"

-- | The tests of the branch.
branchSpec :: Spec
branchSpec = describe "runnableBranch" $ do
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
