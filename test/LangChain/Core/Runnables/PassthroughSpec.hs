-- | Tests for the passthrough runnable, the assignment and the pick.
module LangChain.Core.Runnables.PassthroughSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Runnables
import LangChain.Core.Runnables.TestSupport
import Test.Hspec hiding (parallel)
import Test.QuickCheck (property, ioProperty, (===))

-- | The input of the pick scenarios.
person :: Value
person = object ["name" .= ("John" :: Text), "age" .= (30 :: Int), "city" .= ("New York" :: Text), "country" .= ("USA" :: Text)]

spec :: Spec
spec = describe "the passthrough runnables" $ do
  describe "runnablePassthrough" $
    it "keeps origin and adds one to modified" $
      invoke (runnableParallel [("origin", runnablePassthrough), ("modified", intLambda "add_one" (+ 1))]) (number 1) Nothing
        `shouldReturn` object ["origin" .= (1 :: Int), "modified" .= (2 :: Int)]
  describe "passthroughTap" $
    it "calls a passthrough side function once and still returns the input" $ do
      seen <- newIORef []
      let tap = passthroughTap (\input _ -> atomicModifyIORef' seen (\inputs -> (input : inputs, ())))
      invoke tap (String "hello") Nothing `shouldReturn` String "hello"
      readIORef seen `shouldReturn` [String "hello"]
  describe "runnableAssign" $ do
    it "assigns add_step to {added: 15} on {input: 5}" $ do
      let addTen = runnableLambda (\value _ -> pure (object ["added" .= (inputOf value + 10)])) :: ValueRunnable
          inputOf = \case
            Object fields | Just (Number n) <- KeyMap.lookup "input" fields -> n
            _ -> 0
      invoke (runnableAssign [("add_step", addTen)]) (object ["input" .= (5 :: Int)]) Nothing
        `shouldReturn` object ["input" .= (5 :: Int), "add_step" .= object ["added" .= (15 :: Int)]]
    it "lets an assigned key override the key of the input" $ do
      let two = runnableLambda (\_ _ -> pure (number 2)) :: ValueRunnable
          text = runnableLambda (\_ _ -> pure (String "new")) :: ValueRunnable
      invoke (runnableAssign [("a", two), ("b", text)]) (object ["a" .= (1 :: Int), "b" .= (3 :: Int)]) Nothing
        `shouldReturn` object ["a" .= (2 :: Int), "b" .= ("new" :: Text)]
    it "fails on a value that is not a map with The input to RunnablePassthrough.assign() must be a dict." $
      invoke (runnableAssign [("a", runnablePassthrough)]) (number 1) Nothing `shouldThrow` (== NotAMap)
    it "keeps every input key and assigns every new key, the new value winning" $
      property $ \(inputPairs :: [(Int, Int)]) (assignedPairs :: [(Int, Int)]) -> ioProperty $ do
        let key k = Text.pack ("k" <> show k)
            constant v = runnableLambda (\_ _ -> pure (toJSON v)) :: ValueRunnable
            input = Map.fromList [(key k, v) | (k, v) <- inputPairs]
            assigned = Map.fromList [(key k, v) | (k, v) <- assignedPairs]
            expected = Map.union assigned input
        output <- invoke (runnableAssign [(k, constant v) | (k, v) <- Map.toList assigned]) (toJSON input) Nothing
        pure (output === toJSON expected)
  describe "the pick" $ do
    it "picks name as John and picks name and age as {name: John, age: 30}" $ do
      invoke (pickRunnable (runnablePick ["name"])) person Nothing `shouldReturn` String "John"
      invoke (pickRunnable (runnablePick ["name", "age"])) person Nothing
        `shouldReturn` object ["name" .= ("John" :: Text), "age" .= (30 :: Int)]
    it "returns nothing for an absent single key and for keys that are all absent" $ do
      invoke (pickRunnable (runnablePick ["missing"])) person Nothing `shouldReturn` Null
      invoke (pickRunnable (runnablePick ["missing", "other"])) person Nothing `shouldReturn` Null
    it "fails a pick on 1 with The input to RunnablePassthrough.assign() must be a dict." $
      invoke (pickRunnable (runnablePick ["name"])) (number 1) Nothing `shouldThrow` (== NotAMap)
    it "picks exactly the present keys of several keys" $
      property $ \(present :: [Int]) (wanted :: [Int]) -> ioProperty $ do
        let key k = Key.fromText (Text.pack ("k" <> show k))
            input = KeyMap.fromList [(key k, toJSON k) | k <- present]
            picked = KeyMap.filterWithKey (\k _ -> k `elem` map key wanted) input
            keys = map (Text.pack . ("k" <>) . show) wanted <> ["absent_a", "absent_b"]
        output <- invoke (pickRunnable (runnablePick keys)) (Object input) Nothing
        pure (output === (if KeyMap.null picked then Null else Object picked))
