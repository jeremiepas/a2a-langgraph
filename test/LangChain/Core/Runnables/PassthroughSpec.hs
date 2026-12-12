-- | Tests for the passthrough runnable, covering invoke, assign and pick.
module LangChain.Core.Runnables.PassthroughSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (newIORef, readIORef, modifyIORef')
import LangChain.Core.Runnables.Base
  (Runnable (..), ValueRunnable, fromFunction, invoke, runnableParallel, toValue)
import LangChain.Core.Runnables.Config (Error (..), defaultRunnableConfig)
import LangChain.Core.Runnables.Passthrough
  (passthroughTap, runnableAssign, runnablePick, runnablePassthrough)
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A value runnable that returns the object holding the value of the "input"
-- key plus ten, for example {"added": 15} for an input of {"input": 5}.
addTenRunnable :: ValueRunnable
addTenRunnable =
  Runnable
    { run = Nothing
    , step = \input _config -> case input of
        Object m -> case KeyMap.lookup (Key.fromText "input") m of
          Just (Number n) -> Right (object [ "added" .= (Number (n + 10)) ])
          _ -> Left (Error "missing input")
        _ -> Left (Error "not a dict")
    , stream = Nothing
    , customBatch = Nothing
    }

-- | A dictionary input with the keys name, age and city, for the pick tests.
pickInput :: Value
pickInput =
  object
    [ "name" .= (String "John")
    , "age" .= (Number 30)
    , "city" .= (String "New York")
    ]

spec :: Spec
spec = describe "the passthrough runnable" $ do
  describe "runnablePassthrough" $ do
    it "keeps the input in a parallel map with a modified branch" $
      invoke
        (runnableParallel
          [ ("origin", runnablePassthrough)
          , ("modified", toValue (fromFunction (+ 1) :: Runnable Int Int ()))
          ])
        defaultRunnableConfig
        (Number 1)
        `shouldBe` Right (object [ "origin" .= (Number 1), "modified" .= (Number 2) ])
  describe "passthroughTap" $ do
    it "calls the side function once with the input and returns the input" $ do
      ref <- newIORef ([] :: [Value])
      let tap = \input -> unsafePerformIO (modifyIORef' ref (\acc -> input : acc))
          r = passthroughTap tap
          result = invoke r defaultRunnableConfig (String "hello")
      result `shouldBe` Right (String "hello")
      recorded <- readIORef ref
      recorded `shouldBe` [String "hello"]
  describe "runnableAssign" $ do
    it "merges the parallel map output into the input" $
      invoke
        (runnableAssign [ ("add_step", addTenRunnable) ])
        defaultRunnableConfig
        (object [ "input" .= (Number 5) ])
        `shouldBe` Right (object [ "input" .= (Number 5), "add_step" .= (object [ "added" .= (Number 15) ]) ])
    it "fails when the input is not a dictionary" $
      invoke
        (runnableAssign [ ("add_step", addTenRunnable) ])
        defaultRunnableConfig
        (Number 5)
        `shouldBe` Left (Error "The input to RunnablePassthrough.assign() must be a dict.")
  describe "runnablePick" $ do
    it "picks the value of a single key" $
      invoke (runnablePick ["name"]) defaultRunnableConfig pickInput `shouldBe` Right (String "John")
    it "picks the object of the present keys" $
      invoke (runnablePick ["name", "age"]) defaultRunnableConfig pickInput
        `shouldBe` Right (object [ "name" .= (String "John"), "age" .= (Number 30) ])
    it "picks Null for an absent single key" $
      invoke (runnablePick ["age"]) defaultRunnableConfig (object [ "name" .= (String "John") ])
        `shouldBe` Right Null
    it "picks Null when none of the keys is present" $
      invoke (runnablePick ["age", "city"]) defaultRunnableConfig (object [ "name" .= (String "John") ])
        `shouldBe` Right Null
    it "fails when the input is not a dictionary" $
      invoke (runnablePick ["name"]) defaultRunnableConfig (Number 5)
        `shouldBe` Left (Error "The input to RunnablePassthrough.assign() must be a dict.")
