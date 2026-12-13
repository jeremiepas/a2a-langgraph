-- | Tests for the branch and the router.
module LangChain.Core.Runnables.BranchRouterSpec (spec) where

import Control.Exception (displayException, fromException, throwIO)
import Data.Aeson (Value (..), object, (.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import Test.Hspec hiding (parallel)
import Test.QuickCheck (Fun, applyFun, ioProperty, property, (===))

-- | A condition over integers.
condition :: (Int -> Bool) -> ValueRunnable
condition predicate = coerceToRunnable predicate

-- | A condition over integers that counts its calls.
countingCondition :: IORef Int -> (Int -> Bool) -> ValueRunnable
countingCondition calls predicate =
  toValue (runnableLambda (\x _ -> atomicModifyIORef' calls (\n -> (n + 1, ())) >> pure (predicate x)) :: Runnable Int Bool)

-- | A body over integers that counts its calls.
countingBody :: IORef Int -> (Int -> Int) -> ValueRunnable
countingBody calls function =
  intLambdaIO "body" (\x -> atomicModifyIORef' calls (\n -> (n + 1, ())) >> pure (function x))

spec :: Spec
spec = do
  branchSpec
  routerSpec

branchSpec :: Spec
branchSpec = describe "runnableBranch" $ do
  let branch =
        runnableBranch
          ( (condition (> 100), intLambda "too_big" (const 0))
              :| [ (condition (\x -> x > 0 && x < 5), intLambda "plus_one" (+ 1))
                 , (condition (> 5), intLambda "times_ten" (* 10))
                 ]
          )
          (intLambda "minus_one" (subtract 1))
  it "branches 1 to 2, 10 to 100 and 0 to -1" $ do
    invoke branch (number 1) Nothing `shouldReturn` number 2
    invoke branch (number 10) Nothing `shouldReturn` number 100
    invoke branch (number 0) Nothing `shouldReturn` number (-1)
  it "calls the first condition once and stops before the second" $ do
    conditionCalls <- newIORef 0
    bodyCalls <- newIORef 0
    let same = countingCondition conditionCalls (> 0)
        counted = runnableBranch ((same, countingBody bodyCalls (+ 1)) :| [(same, countingBody bodyCalls (+ 2))]) (intLambda "default" id)
    invoke counted (number 1) Nothing `shouldReturn` number 2
    readIORef conditionCalls `shouldReturn` 1
    readIORef bodyCalls `shouldReturn` 1
  it "propagates x is too large from the selected body" $ do
    let failing = intLambdaIO "failing" (\_ -> throwIO (ValueError "x is too large"))
        guarded = runnableBranch ((condition (> 500), failing) :| []) (intLambda "default" id)
    invoke guarded (number 1000) Nothing `shouldThrow` (== ValueError "x is too large")
  it "refuses one condition and one body with RunnableBranch requires at least two branches" $ do
    case runnableBranchFrom [branchCase ((> 0) :: Int -> Bool) ((+ 1) :: Int -> Int)] of
      Left failure -> failure `shouldBe` BranchArity
      Right _ -> expectationFailure "a branch of one argument was built"
    displayFailure BranchArity `shouldBe` "RunnableBranch requires at least two branches"
  it "coerces conditions and bodies from runnables and callables" $ do
    built <- either throwIO pure $
      runnableBranchFrom
        [ branchCase ((> 0) :: Int -> Bool) (intLambda "plus_one" (+ 1))
        , branchDefault ((subtract 1) :: Int -> Int)
        ]
    invoke built (number 1) Nothing `shouldReturn` number 2
    invoke built (number 0) Nothing `shouldReturn` number (-1)
  it "selects the body of the first condition that holds, or the default" $
    property $ \(thresholds :: [Int]) (x :: Int) -> ioProperty $ do
      let pairs = [(condition (> t), intLambda "pick" (const i)) | (i, t) <- zip [0 ..] thresholds]
          expected = case [i | (i, t) <- zip [0 :: Int ..] thresholds, x > t] of
            i : _ -> i
            [] -> -1
      case pairs of
        [] -> pure (property True)
        first : rest -> do
          output <- invoke (runnableBranch (first :| rest) (intLambda "default" (const (-1)))) (number (fromIntegral x)) Nothing
          pure (output === number (fromIntegral expected))

-- | The message of a runnable failure.
displayFailure :: RunnablesError -> String
displayFailure = displayException

-- | A routing map with a key and an input.
routed :: Text -> Value -> Value
routed key input = object ["key" .= key, "input" .= input]

routerSpec :: Spec
routerSpec = describe "routerRunnable" $ do
  let router = routerRunnable [("add", intLambda "add" (+ 1)), ("square", intLambda "square" (\x -> x * x))]
  it "routes key square with input 3 to the square runnable and returns 9" $
    invoke router (routed "square" (number 3)) Nothing `shouldReturn` number 9
  it "routes a math and an english element to their own chains and returns [4, 2]" $ do
    let maths = runnableLambda (\_ _ -> pure (String "4")) :: ValueRunnable
        english = runnableLambda (\_ _ -> pure (String "2")) :: ValueRunnable
        chains = routerRunnable [("math", maths), ("english", english)]
    batch chains [routed "math" (String "2 + 2"), routed "english" (String "two")] Nothing
      `shouldReturn` [String "4", String "2"]
  it "refuses an unknown key with No runnable associated with key 'missing'" $ do
    invoke router (routed "missing" (number 1)) Nothing `shouldThrow` (== UnknownRouterKey "missing")
    displayFailure (UnknownRouterKey "missing") `shouldBe` "No runnable associated with key 'missing'"
  it "refuses a batch with an unknown key before invoking any runnable" $ do
    calls <- newIORef 0
    let counted = routerRunnable [("add", countingBody calls (+ 1))]
    batch counted [routed "add" (number 1), routed "missing" (number 1)] Nothing `shouldThrow` (== UnknownRouterKeys)
    readIORef calls `shouldReturn` 0
  it "returns a failed element in place under ReturnErrors" $ do
    let failing = intLambdaIO "failing" (\_ -> throwIO (ValueError "no"))
        mixed = routerRunnable [("add", intLambda "add" (+ 1)), ("fail", failing)]
    results <- batchResults mixed [routed "add" (number 1), routed "fail" (number 1)] Nothing
    length results `shouldBe` 2
    case results of
      [BatchOk first, BatchFailed second] -> do
        first `shouldBe` number 2
        fromException second `shouldBe` Just (ValueError "no")
      _ -> expectationFailure ("unexpected results: " <> show results)
  it "routes every key to its own runnable" $
    property $ \(choices :: [Bool]) (f :: Fun Int Int) -> ioProperty $ do
      let chosen = routerRunnable [("f", intLambda "f" (applyFun f)), ("id", intLambda "id" id)]
          inputs = [routed (if c then "f" else "id") (number (fromIntegral i)) | (i, c) <- zip [0 :: Int ..] choices]
          expected = [number (fromIntegral (if c then applyFun f i else i)) | (i, c) <- zip [0 :: Int ..] choices]
      outputs <- batch chosen inputs Nothing
      pure (outputs === expected)
  it "names its runs RouterRunnable" $ do
    (handler, events) <- recorder "router"
    _ <- invoke router (routed "add" (number 1)) (Just (handlersConfig [handler]))
    map startName . chainStarts <$> events `shouldReturn` [Just "RouterRunnable", Just "add"]
