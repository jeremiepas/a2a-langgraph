-- | Tests for the runnable graph engine: invoking a 'Runnable' with one value,
-- filling in the defaults of an absent configuration, and the propagation of a
-- runnable's error.
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module LangChain.Core.Runnables.RunnablesSpec (spec) where

import Control.Exception (try)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.Text (Text, splitOn)
import LangChain.Core.Runnables.Base
  ( LambdaResult (..)
  , runnableGenerator
  , runnableLambda
  , runnableSequence
  , runnableEach
  , runnableParallel
  , sequenceToValue
  , sequenceFirst
  , sequenceMiddle
  , sequenceLast
  , sequenceConcat
  )
import LangChain.Core.Runnables.Callbacks
  (CallbackEvent (EvChainEnd, EvChainStart), CallbackHandler (..), defaultHandlerIgnore)
import LangChain.Core.Runnables.Config (Error (Error))
import LangChain.Core.Runnables.Iter (Stream (..), streamOfList, streamNext)
import LangChain.Core.Runnables.Node (runnableCall)
import LangChain.Core.Runnables.Types
  ( RunnableConfig
  , batch
  , batchResults
  , BatchMode (RaiseOnError, ReturnErrors)
  , BatchResult (BatchOk, BatchFailed)
  , callbacks
  , concurrencyLimit
  , configsForBatch
  , defaultBatch
  , defaultRunnableConfig
  , ensureConfig
  , fromFunction
  , invoke
  , metadata
  , recursionLimit
  , Runnable (Runnable)
  , runnableStream
  , runnableTransform
  , runId
  , tags
  , toValue
  , withChainRun
  , ValueRunnable
  )
import LangChain.Core.Runnables.Utils (addValues, indentLinesAfterFirst, nodeNameFrom)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A value runnable that maps the input "1" to the output "2".
valueRunnableWith :: Value -> Value
valueRunnableWith (String "1") = String "2"
valueRunnableWith other = other

-- | A concrete configuration pinned to the unit callback type, so the polymorphic
-- callback type variable is resolved and the configuration comparisons are unambiguous.
testConfig :: RunnableConfig ()
testConfig = defaultRunnableConfig

-- | A runnable that always raises the same error.
--
-- GHC infers the runnable's type from the argument kinds and the lambda body, so no
-- explicit signature is needed: the step's body 'Left (Error "boom")' fixes the
-- result kind to the inputs used elsewhere.
erroringRunnable :: Runnable i o c
erroringRunnable = Runnable (Nothing :: Maybe (RunnableConfig c)) (\_input _config -> Left (Error "boom")) Nothing Nothing

-- | A value runnable that always raises the same error, so a call through
-- 'runnableCall' returns the error of a step that returns a 'Value'.
valueErroringRunnable :: ValueRunnable
valueErroringRunnable = Runnable (Nothing :: Maybe (RunnableConfig ())) (\_input _config -> Left (Error "boom")) Nothing Nothing

-- | A value runnable that records the inputs of every batch it is given into the
-- given 'IORef', in order, and returns them unchanged, so a test can verify which
-- inputs a step of a sequence batch received and in what order.
spyBatchRunnable :: IORef [Value] -> ValueRunnable
spyBatchRunnable events =
  Runnable
    Nothing
    (\input _config -> Right input)
    Nothing
    (Just (\_config _mode inputs -> do
        modifyIORef' events (\acc -> acc ++ inputs)
        pure (map BatchOk inputs)
      ))

-- | Build a JSON array value from a list of strings.
jsonList :: [Text] -> Value
jsonList = toJSON

-- | A value step that splits a comma-separated string into a list of strings,
-- passing any other value through unchanged.
splitValue :: Value -> Value
splitValue (String s) = jsonList (splitOn ", " s)
splitValue other = other

-- | Read every item of a stream, in order.
readAll :: Stream a -> IO [a]
readAll stream = do
  item <- streamNext stream
  case item of
    Nothing -> pure []
    Just x -> do
      rest <- readAll stream
      pure (x : rest)

-- | Add the value chunks of a list together with 'addValues', returning the first
-- error encountered when two values cannot be added.
addChunks :: [Value] -> Either Error Value
addChunks [] = Right Null
addChunks (x : xs) = foldl' step (Right x) xs
  where
    step :: Either Error Value -> Value -> Either Error Value
    step acc chunk = case acc of
      Left e  -> Left e
      Right v -> addValues v chunk

-- | The number of keys of a JSON object value, or zero when it is not an object.
objectKeyCount :: Value -> Int
objectKeyCount (Object m) = length m
objectKeyCount _ = 0

-- | A callback handler that records every event it receives, newest first.
recordingHandler :: IORef [CallbackEvent] -> CallbackHandler
recordingHandler events =
  CallbackHandler
    { handlerName = "recorder"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = True
    , handlerOn = \event -> modifyIORef' events (\acc -> event : acc)
    }

-- | Whether an event is the start of a chain run.
isChainStart :: CallbackEvent -> Bool
isChainStart (EvChainStart {}) = True
isChainStart _ = False

-- | Whether an event is the end of a chain run.
isChainEnd :: CallbackEvent -> Bool
isChainEnd (EvChainEnd {}) = True
isChainEnd _ = False

-- | A recursive lambda: for x < 10 it returns a lambda that recurses to x + 1,
-- otherwise it returns the value x.
simpleRecursion :: Int -> Runnable Int Int ()
simpleRecursion x =
  if x < 10
    then runnableLambda (\_config _input -> Right (LambdaRunnable (simpleRecursion (x + 1))))
    else runnableLambda (\_config _input -> Right (LambdaValue x))

spec :: Spec
spec = describe "the runnable graph engine" $ do
  describe "invoke" $ do
    it "invokes a value runnable built from a function" $
      invoke (fromFunction valueRunnableWith :: ValueRunnable) defaultRunnableConfig (String "1") `shouldBe` Right (String "2")
    it "returns the error a runnable raises unchanged" $
      (invoke erroringRunnable defaultRunnableConfig (String "1") :: Either Error Value) `shouldBe` Left (Error "boom")
  describe "runnableCall" $ do
    it "round-trips a value through a runnable with a configuration" $
      runnableCall (fromFunction valueRunnableWith :: ValueRunnable) (String "1") defaultRunnableConfig `shouldBe` Right (String "2")
    it "returns the error a runnable raises unchanged" $
      runnableCall valueErroringRunnable (String "1") defaultRunnableConfig `shouldBe` Left (Error "boom")
  describe "withChainRun" $ do
    it "records one chain start and one chain end for one invocation" $ do
      events <- newIORef ([] :: [CallbackEvent])
      let handler = recordingHandler events
          config = defaultRunnableConfig { callbacks = [handler] } :: RunnableConfig CallbackHandler
      result <- withChainRun config "chain" (String "1") Nothing $ \_manager _config -> pure (String "2")
      result `shouldBe` String "2"
      recorded <- readIORef events
      length [event | event <- recorded, isChainStart event] `shouldBe` 1
      length [event | event <- recorded, isChainEnd event] `shouldBe` 1
      length recorded `shouldBe` 2
  describe "the configuration of an absent configuration" $ do
    it "fills in the defaults of an absent configuration" $
      (ensureConfig Nothing :: RunnableConfig ()) `shouldBe` testConfig
    it "uses the default recursion limit" $
      recursionLimit testConfig `shouldBe` 25
    it "carries no tags" $
      tags testConfig `shouldBe` []
    it "carries no metadata" $
      metadata testConfig `shouldBe` []
    it "carries no callbacks" $
      callbacks testConfig `shouldBe` []
    it "has no concurrency limit" $
      concurrencyLimit testConfig `shouldBe` Nothing
  describe "batching" $ do
    it "keeps the order of the batch" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchOk 3, BatchOk 4]
    it "runs each input with the configuration of its position" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- defaultBatch r (configsForBatch cfg ([1, 2, 3] :: [Int])) [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchOk 3, BatchOk 4]
    it "runs at most the concurrency limit at once over ten inputs" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig { concurrencyLimit = Just 3 } :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1 .. 10]
      results `shouldBe` map BatchOk [2 .. 11]
    it "returns a failing element in place and keeps running the others" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
              Nothing
              Nothing
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors [1, 2, 3]
      results `shouldBe` [BatchOk 2, BatchFailed (Error "boom"), BatchOk 4]
    it "returns the outputs of a batch in order" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- batch r cfg [1, 2, 3]
      outcome `shouldBe` Right [2, 3, 4]
    it "returns the first error of a batch" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
              Nothing
              Nothing
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- batch r cfg [1, 2, 3]
      outcome `shouldBe` Left (Error "boom")
    it "rethrows the first failure in raise-on-error mode" $ do
      let r :: Runnable Int Int ()
          r = Runnable (Nothing :: Maybe (RunnableConfig ()))
              (\input _config -> if input == 2 then Left (Error "boom") else Right (input + 1))
              Nothing
              Nothing
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      outcome <- try (batchResults r cfg RaiseOnError [1, 2, 3] :: IO [BatchResult Int])
      outcome `shouldBe` Left (Error "boom")
    it "copies one configuration per element and applies its run id only to the first" $ do
      let cfg = defaultRunnableConfig { runId = Just "r1" } :: RunnableConfig ()
      configsForBatch cfg ([1, 2, 3] :: [Int]) `shouldBe` [cfg, cfg { runId = Nothing }, cfg { runId = Nothing }]
    it "returns an empty list for an empty batch" $ do
      let r = fromFunction (+ 1) :: Runnable Int Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      results <- batchResults r cfg ReturnErrors []
      results `shouldBe` []
  describe "toValue" $ do
    it "round-trips a Text lambda converted to a value runnable" $
      invoke (toValue (fromFunction id :: Runnable Text Text ())) defaultRunnableConfig (String "a")
        `shouldBe` Right (String "a")
    it "round-trips a batch of Text values through a converted runnable" $ do
      let r = toValue (fromFunction id :: Runnable Text Text ())
      results <- batchResults r defaultRunnableConfig ReturnErrors [String "a", String "b"]
      results `shouldBe` [BatchOk (String "a"), BatchOk (String "b")]
  describe "streaming" $ do
    it "streams the single invoke result 2 and ends" $ do
      let r = fromFunction valueRunnableWith :: ValueRunnable
      stream <- runnableStream r defaultRunnableConfig (String "1")
      chunks <- readAll stream
      chunks `shouldBe` [String "2"]
  describe "transforming" $ do
    it "transforms the identity lambda over the chunks a and b into ab" $ do
      let r = fromFunction id :: ValueRunnable
      stream <- streamOfList ([String "a", String "b"] :: [Value])
      transformed <- runnableTransform r defaultRunnableConfig stream
      chunks <- readAll transformed
      chunks `shouldBe` [String "ab"]
    it "keeps the last chunk when the next chunk is not addable" $ do
      let r = fromFunction id :: ValueRunnable
      stream <- streamOfList ([String "a", Number 5] :: [Value])
      transformed <- runnableTransform r defaultRunnableConfig stream
      chunks <- readAll transformed
      chunks `shouldBe` [Number 5]
  describe "runnableLambda" $ do
    it "invokes a lambda that returns a value" $
      invoke (runnableLambda (\_config x -> Right (LambdaValue (x + 1))) :: Runnable Int Int ())
        defaultRunnableConfig 1 `shouldBe` Right 2
    it "invokes a recursive lambda that returns runnables" $
      invoke (simpleRecursion 5) defaultRunnableConfig 5 `shouldBe` Right 10
    it "raises a recursion error when the limit is reached" $ do
      let cfg = defaultRunnableConfig { recursionLimit = 9 } :: RunnableConfig ()
      invoke (simpleRecursion 0) cfg 0 `shouldBe` Left (Error "Recursion limit reached.")
    it "streams the chunks of a generator lambda one by one" $ do
      let r = runnableLambda (\_config _input -> Right (LambdaChunks [String "a", String "b"])) :: ValueRunnable
      stream <- runnableStream r defaultRunnableConfig (String "1")
      chunks <- readAll stream
      chunks `shouldBe` [String "a", String "b"]
    it "accumulates the chunks of a generator lambda on invoke" $
      invoke (runnableLambda (\_config _input -> Right (LambdaChunks [String "a", String "b"])) :: ValueRunnable)
        defaultRunnableConfig (String "1") `shouldBe` Right (String "ab")
  describe "runnableGenerator" $ do
    it "streams a generator runnable as 1, 2, 3 and invokes it to 6" $ do
      let r = runnableGenerator (\_ -> [1, 2, 3]) :: Runnable (Maybe Int) Int ()
      invoke r defaultRunnableConfig Nothing `shouldBe` Right 6
      stream <- runnableStream r defaultRunnableConfig Nothing
      chunks <- readAll stream
      chunks `shouldBe` [1, 2, 3]
    it "accumulates a generator runnable to 6 on invoke and [6, 6] on batch" $ do
      let r = runnableGenerator (\_ -> [1, 2, 3]) :: Runnable (Maybe Int) Int ()
      let cfg = defaultRunnableConfig :: RunnableConfig ()
      invoke r cfg Nothing `shouldBe` Right 6
      results <- batchResults r cfg ReturnErrors [Nothing, Nothing]
      results `shouldBe` [BatchOk 6, BatchOk 6]
  describe "addValues" $ do
    it "adds three object chunks and rebuilds one object" $ do
      let chunk1 = object [ "chat" .= object [ "content" .= ("i" :: Text) ] ]
          chunk2 = object [ "chat" .= object [ "content" .= ("'m a chatbot" :: Text) ] ]
          chunk3 = object [ "llm" .= ("i'm a textbot" :: Text) ]
          expected = object
            [ "chat" .= object [ "content" .= ("i'm a chatbot" :: Text) ]
            , "llm" .= ("i'm a textbot" :: Text)
            ]
      addChunks [chunk1, chunk2, chunk3] `shouldBe` Right expected
    it "takes the right value for a key absent from the left" $ do
      let left = object [ "a" .= (1 :: Int) ]
          right = object [ "b" .= (2 :: Int) ]
      addValues left right `shouldBe` Right (object [ "a" .= (1 :: Int), "b" .= (2 :: Int) ])
    it "takes the right value for a key whose left value is null" $ do
      let left = object [ "data" .= Null ]
          right = object [ "data" .= object [ "a" .= (1 :: Int) ] ]
      addValues left right `shouldBe` Right (object [ "data" .= object [ "a" .= (1 :: Int) ] ])
    it "keeps the left value for a null right value" $ do
      let left = object [ "data" .= object [ "a" .= (1 :: Int) ] ]
          right = object [ "data" .= Null ]
      addValues left right `shouldBe` Right (object [ "data" .= object [ "a" .= (1 :: Int) ] ])
    it "adds shared numbers, strings and arrays recursively" $ do
      let left = object [ "count" .= (1 :: Int), "text" .= ("a" :: Text), "items" .= ([1, 2] :: [Int]) ]
          right = object [ "count" .= (2 :: Int), "text" .= ("b" :: Text), "items" .= ([3] :: [Int]) ]
      addValues left right
        `shouldBe` Right (object [ "count" .= (3 :: Int), "text" .= ("ab" :: Text), "items" .= ([1, 2, 3] :: [Int]) ])
    it "fails with a typed error on incompatible values" $ do
      let left = object [ "count" .= (1 :: Int) ]
          right = object [ "count" .= ("some_string" :: Text) ]
      addValues left right
        `shouldBe` Left (Error "Cannot add incompatible types for key \"count\": 'number' and 'string'.")
  describe "indentLinesAfterFirst" $ do
    it "indents the lines after the first one with one space" $
      indentLinesAfterFirst "line 1\nline 2\nline 3" "1" `shouldBe` "line 1\n line 2\n line 3"
    it "indents the lines after the first one with two spaces" $
      indentLinesAfterFirst "line 1\nline 2\nline 3" "ax" `shouldBe` "line 1\n  line 2\n  line 3"
    it "keeps a single line unchanged" $
      indentLinesAfterFirst "only" "1" `shouldBe` "only"
    it "keeps the text unchanged when it ends with a newline" $
      indentLinesAfterFirst "line 1\nline 2\n" "1" `shouldBe` "line 1\n line 2"
  describe "nodeNameFrom" $ do
    it "keeps a UUID identifier unchanged" $
      nodeNameFrom "f47ac10b-58cc-4372-a567-0e02b2c3d479" `shouldBe` "f47ac10b-58cc-4372-a567-0e02b2c3d479"
    it "keeps a readable identifier unchanged" $
      nodeNameFrom "ask_question" `shouldBe` "ask_question"
    it "takes the part after the last colon of a subgraph identifier" $
      nodeNameFrom "sub:meow" `shouldBe` "meow"
    it "takes the part after the last colon of a nested subgraph identifier" $
      nodeNameFrom "sub:a:b" `shouldBe` "b"
  describe "runnableSequence" $ do
    it "composes add-one then times-two to 4 on 1 and [4, 6, 8] on [1, 2, 3]" $ do
      let addOne = toValue (fromFunction (+ 1) :: Runnable Int Int ())
          timesTwo = toValue (fromFunction (* 2) :: Runnable Int Int ())
          composed = runnableSequence [addOne] `sequenceConcat` runnableSequence [timesTwo]
      invoke (sequenceToValue composed) defaultRunnableConfig (Number 1) `shouldBe` Right (Number 4)
      outcome <- batch (sequenceToValue composed) defaultRunnableConfig [Number 1, Number 2, Number 3]
      outcome `shouldBe` Right [Number 4, Number 6, Number 8]
    it "flattens two sequences into the left first, left middle, right first and middle, and right last" $ do
      let mkStep n = toValue (fromFunction (const n) :: Runnable Int Int ())
          left = runnableSequence [mkStep 1, mkStep 2, mkStep 3]
          right = runnableSequence [mkStep 4, mkStep 5, mkStep 6]
          combined = left `sequenceConcat` right
      invoke (sequenceFirst combined) defaultRunnableConfig (Number 0) `shouldBe` Right (Number 1)
      invoke (sequenceLast combined) defaultRunnableConfig (Number 0) `shouldBe` Right (Number 6)
      map (\step -> invoke step defaultRunnableConfig (Number 0)) (sequenceMiddle combined)
        `shouldBe` [Right (Number 2), Right (Number 3), Right (Number 4), Right (Number 5)]
    it "batches each step in order and pipes each transform into the next" $ do
      events1 <- newIORef ([] :: [Value])
      events2 <- newIORef ([] :: [Value])
      let spy1 = spyBatchRunnable events1
          spy2 = spyBatchRunnable events2
          composed = runnableSequence [spy1, spy2]
      outcome <- batch (sequenceToValue composed) defaultRunnableConfig [Number 1, Number 2, Number 3]
      outcome `shouldBe` Right [Number 1, Number 2, Number 3]
      received1 <- readIORef events1
      received2 <- readIORef events2
      received1 `shouldBe` [Number 1, Number 2, Number 3]
      received2 `shouldBe` [Number 1, Number 2, Number 3]
    it "streams a sequence by piping the transform of each step into the next" $ do
      let gen = runnableGenerator (\_ -> [Number 1, Number 2, Number 3]) :: ValueRunnable
          identity = fromFunction id :: ValueRunnable
          composed = runnableSequence [identity, gen]
      stream <- runnableStream (sequenceToValue composed) defaultRunnableConfig (Number 0)
      chunks <- readAll stream
      chunks `shouldBe` [Number 1, Number 2, Number 3]
  describe "runnableEach" $ do
    it "maps the splitting runnable over the tuple (a, b; c) to [[a, b], [c]]" $ do
      let splitting = fromFunction splitValue :: ValueRunnable
      invoke (runnableEach splitting) defaultRunnableConfig [String "a, b", String "c"]
        `shouldBe` Right [jsonList ["a", "b"], jsonList ["c"]]
    it "maps the mapping twice over nested elements" $ do
      let splitting = fromFunction splitValue :: ValueRunnable
      invoke (runnableEach (runnableEach splitting)) defaultRunnableConfig [[String "a, b", String "c"], [String "c, e"]]
        `shouldBe` Right
          [ [jsonList ["a", "b"], jsonList ["c"]]
          , [jsonList ["c", "e"]] ]
  describe "runnableParallel" $ do
    it "runs mul_2 and mul_5 on the same input 1 and returns {mul_2: 2, mul_5: 5}" $ do
      let mul2 = toValue (fromFunction (* 2) :: Runnable Int Int ())
          mul5 = toValue (fromFunction (* 5) :: Runnable Int Int ())
          parallel = runnableParallel [ ("mul_2", mul2), ("mul_5", mul5) ]
      invoke parallel defaultRunnableConfig (Number 1)
        `shouldBe` Right (object [ "mul_2" .= (Number 2), "mul_5" .= (Number 5) ])
    it "streams one key per chunk and sums the chunks back to the three final outputs" $ do
      let a = runnableGenerator (\_ -> [Number 1, Number 2]) :: ValueRunnable
          b = runnableGenerator (\_ -> [Number 3, Number 4]) :: ValueRunnable
          c = runnableGenerator (\_ -> [Number 5, Number 6]) :: ValueRunnable
          parallel = runnableParallel [ ("a", a), ("b", b), ("c", c) ]
      stream <- runnableStream parallel defaultRunnableConfig (Number 1)
      chunks <- readAll stream
      map objectKeyCount chunks `shouldBe` [1, 1, 1, 1, 1, 1]
      addChunks chunks `shouldBe` Right (object [ "a" .= (Number 3), "b" .= (Number 7), "c" .= (Number 11) ])
    it "returns an empty map for an empty parallel map" $ do
      invoke (runnableParallel []) defaultRunnableConfig (Number 1) `shouldBe` Right (object [])
