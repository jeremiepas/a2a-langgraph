-- | Tests for the call interface and the combinators of the runnable layer:
-- invoke, batch, stream and transform with their defaults, lambdas and
-- generators, sequences, the mapping over a list, parallel maps, coercion,
-- binding, the chunk @+@ and the small text helpers.
module LangChain.Core.Runnables.RunnablesSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (fromException, throwIO)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Callbacks.Base (CallbackSpec (..), RunId (..))
import LangChain.Core.Callbacks.Config (configRecursionLimit)
import LangChain.Core.Runnables
import LangChain.Core.Runnables.Base
  ( bindingArgs
  , mkRunnable
  , sequenceFirst
  , sequenceLast
  , sequenceMiddle
  )
import LangChain.Core.Runnables.TestSupport
import LangChain.Core.Runnables.Utils (indentLinesAfterFirst, nodeNameFrom)
import Test.Hspec hiding (parallel)
import Test.QuickCheck
  ( NonNegative (..)
  , Positive (..)
  , ioProperty
  , property
  , (===)
  )

-- | Add one to an integer value.
addOne :: ValueRunnable
addOne = intLambda "add_one" (+ 1)

-- | Multiply an integer value by two.
timesTwo :: ValueRunnable
timesTwo = intLambda "times_two" (* 2)

-- | A probe that records the configuration of each call and returns its input.
probe :: IO (ValueRunnable, IO [RunnableConfig])
probe = do
  seen <- newIORef []
  let runnable = mkRunnable "probe" (\input config -> atomicModifyIORef' seen (\cs -> (config : cs, ())) >> pure input)
  pure (runnable, reverse <$> readIORef seen)

-- | A text runnable that splits on commas and trims each piece.
splitter :: ValueRunnable
splitter =
  withName "splitter" . toValue $
    (runnableLambda (\text _ -> pure (map Text.strip (Text.splitOn "," text))) :: Runnable Text [Text])

-- | A generator that ignores its input and yields the given values.
yielding :: [Value] -> ValueRunnable
yielding values = runnableGenerator (\_ _ -> streamOfList values)

spec :: Spec
spec = describe "the runnable call interface" $ do
  invokeSpec
  batchSpec
  streamSpec
  lambdaSpec
  generatorSpec
  sequenceSpec
  eachSpec
  parallelSpec
  coerceSpec
  bindingSpec
  valuesSpec
  propertySpec

invokeSpec :: Spec
invokeSpec = describe "invoke" $ do
  it "invokes the add-one lambda on 1 and returns 2" $
    invoke addOne (number 1) Nothing `shouldReturn` number 2
  it "fills an absent configuration with no tag, metadata or callback, recursion limit 25 and no concurrency limit" $ do
    (runnable, seen) <- probe
    _ <- invoke runnable (number 1) Nothing
    configs <- seen
    length configs `shouldBe` 1
    config <- case configs of
      [only] -> pure only
      _ -> fail "expected one configuration"
    rcTags config `shouldBe` []
    rcMetadata config `shouldBe` Map.empty
    case rcCallbacks config of
      NoCallbacks -> pure ()
      _ -> expectationFailure "the completed configuration carries callbacks"
    configRecursionLimit config `shouldBe` 25
    rcMaxConcurrency config `shouldBe` Nothing
  it "raises the failure of the invoked code unchanged" $ do
    let failing = intLambdaIO "failing" (\_ -> throwIO (ValueError "boom"))
    invoke failing (number 1) Nothing `shouldThrow` (== ValueError "boom")
  it "round-trips a value through runnableCall with a configuration" $
    runnableCall addOne (number 41) defaultRunnableConfig `shouldReturn` number 42
  it "round-trips a Text lambda converted to a value runnable" $ do
    let exclaim = toValue (runnableLambda (\text _ -> pure (text <> "!")) :: Runnable Text Text)
    invoke exclaim (String "a") Nothing `shouldReturn` String "a!"
  it "fails a value that does not parse as the input type with InputParse" $
    invoke addOne (String "x") Nothing `shouldThrow` \case
      InputParse {} -> True
      _ -> False

batchSpec :: Spec
batchSpec = describe "batch" $ do
  it "batches add-one on [1, 2, 3] to [2, 3, 4] in input order" $
    batch addOne (map number [1, 2, 3]) Nothing `shouldReturn` map number [2, 3, 4]
  it "keeps the input order when the invocations finish out of order" $ do
    let slowFirst = intLambdaIO "slow_first" (\x -> threadDelay ((4 - x) * 20000) >> pure x)
    batch slowFirst (map number [1, 2, 3]) Nothing `shouldReturn` map number [1, 2, 3]
  it "returns the failure of bar in place when batching foo and bar with ReturnErrors" $ do
    let failOnBar = toValue (runnableLambda (\text _ -> if text == ("bar" :: Text) then throwIO (ValueError "bar") else pure text) :: Runnable Text Text)
    results <- batchResults failOnBar [String "foo", String "bar"] Nothing
    length results `shouldBe` 2
    case results of
      [BatchOk first, BatchFailed second] -> do
        first `shouldBe` String "foo"
        fromException second `shouldBe` Just (ValueError "bar")
      _ -> expectationFailure ("unexpected results: " <> show results)
  it "raises the failure of the first failed input in input order" $ do
    let failing = intLambdaIO "failing" (\x -> if x > 1 then throwIO (ValueError (Text.pack (show x))) else pure x)
    batch failing (map number [1, 2, 3]) Nothing `shouldThrow` (== ValueError "2")
  it "runs at most three of ten invocations at once and returns all ten outputs" $ do
    (wrap, peak) <- inFlightCounter
    let counted = intLambdaIO "counted" (wrap . pure)
        config = defaultRunnableConfig {rcMaxConcurrency = Just 3}
    outputs <- within (batch counted (map number [1 .. 10]) (Just config))
    outputs `shouldBe` map number [1 .. 10]
    maximum' <- peak
    maximum' `shouldSatisfy` (<= 3)
    maximum' `shouldSatisfy` (> 1)
  it "runs more than three invocations at once without a limit" $ do
    (wrap, peak) <- inFlightCounter
    let counted = intLambdaIO "counted" (wrap . pure)
    _ <- within (batch counted (map number [1 .. 10]) Nothing)
    peak >>= (`shouldSatisfy` (> 3))
  it "copies one configuration per element and applies its run id only to the first" $ do
    (runnable, seen) <- probe
    let config = defaultRunnableConfig {rcRunId = Just (RunId "first"), rcTags = ["t"]}
    _ <- batch runnable (map number [1, 2, 3]) (Just config)
    configs <- seen
    length configs `shouldBe` 3
    sort (map rcRunId configs) `shouldBe` [Nothing, Nothing, Just (RunId "first")]
    map rcTags configs `shouldBe` replicate 3 ["t"]
  it "returns an empty list for an empty batch" $
    batch addOne [] Nothing `shouldReturn` []

streamSpec :: Spec
streamSpec = describe "stream and transform" $ do
  it "streams the single invoke result 2 and ends" $ do
    chunks <- stream addOne (number 1) Nothing >>= streamToList
    chunks `shouldBe` [number 2]
  it "transforms the identity lambda over the chunks a and b into ab" $ do
    let identity = runnableLambda (\value _ -> pure value) :: ValueRunnable
    source <- streamOfList [String "a", String "b"]
    chunks <- transform identity source Nothing >>= streamToList
    chunks `shouldBe` [String "ab"]
  it "keeps the last chunk when the next chunk is not addable" $ do
    let identity = runnableLambda (\value _ -> pure value) :: ValueRunnable
    source <- streamOfList [String "a", number 1]
    chunks <- transform identity source Nothing >>= streamToList
    chunks `shouldBe` [number 1]
  it "transforms an empty stream into an empty stream" $ do
    source <- streamOfList []
    chunks <- transform addOne source Nothing >>= streamToList
    chunks `shouldBe` []

lambdaSpec :: Spec
lambdaSpec = describe "runnableLambda" $ do
  it "invokes a recursive lambda to 10 from 5 and raises RecursionError on 0 with limit 9" $ do
    let simple :: Int -> LambdaResult Int Int
        simple x
          | x < 10 = LambdaRunnable (runnableLambdaResult (\_ _ -> pure (simple (x + 1))))
          | otherwise = LambdaValue x
        recursive = runnableLambdaResult (\x _ -> pure (simple x))
    invoke recursive 5 Nothing `shouldReturn` 10
    invoke recursive 0 (Just defaultRunnableConfig {rcRecursionLimit = Just 9}) `shouldThrow` \case
      RecursionLimitReached {} -> True
      _ -> False
  it "lowers the recursion limit by one for a returned runnable" $ do
    (runnable, seen) <- probe
    let returning = runnableLambdaResult (\_ _ -> pure (LambdaRunnable runnable)) :: ValueRunnable
    _ <- invoke returning (number 1) Nothing
    map configRecursionLimit <$> seen `shouldReturn` [24]
  it "streams a generator-function lambda as a then b and invokes it to ab" $ do
    let chunked = runnableLambdaResult (\_ _ -> pure (LambdaChunks [String "a", String "b"])) :: ValueRunnable
    (stream chunked Null Nothing >>= streamToList) `shouldReturn` [String "a", String "b"]
    invoke chunked Null Nothing `shouldReturn` String "ab"
  it "fails a generator-function lambda that yields no chunk with EmptyChunks" $ do
    let empty = runnableLambdaResult (\_ _ -> pure (LambdaChunks [])) :: ValueRunnable
    invoke empty Null Nothing `shouldThrow` (== EmptyChunks "RunnableLambda")
  it "gives the function the configuration of a child of its run" $ do
    (handler, events) <- recorder "lambda-recorder"
    let nested = runnableLambda (\value config -> invoke addOne value (Just config)) :: ValueRunnable
    invoke nested (number 1) (Just (handlersConfig [handler])) `shouldReturn` number 2
    starts <- chainStarts <$> events
    map startName starts `shouldBe` [Just "RunnableLambda", Just "add_one"]
    case starts of
      [outer, inner] -> startParent inner `shouldBe` Just (startRunId outer)
      _ -> expectationFailure "expected two chain starts"

generatorSpec :: Spec
generatorSpec = describe "runnableGenerator" $ do
  it "streams a generator runnable as 1, 2, 3 and invokes it to 6" $ do
    let generator = yielding (map number [1, 2, 3])
    (stream generator Null Nothing >>= streamToList) `shouldReturn` map number [1, 2, 3]
    invoke generator Null Nothing `shouldReturn` number 6
  it "accumulates a generator runnable to 6 on invoke and [6, 6] on batch" $
    batch (yielding (map number [1, 2, 3])) [Null, Null] Nothing `shouldReturn` [number 6, number 6]
  it "emits each output chunk before its input ends" $ do
    channel <- newChan
    let source = Stream (readChan channel)
        plusOne = runnableGenerator (\input _ -> pure (Stream (fmap (fmap (\case Number n -> Number (n + 1); other -> other)) (streamNext input))))
    output <- transform plusOne source Nothing
    writeChan channel (Just (number 1))
    within (streamNext output) `shouldReturn` Just (number 2)
    writeChan channel (Just (number 2))
    writeChan channel Nothing
    within (streamToList output) `shouldReturn` [number 3]
  it "fails a generator that yields no chunk with EmptyChunks" $
    invoke (yielding []) Null Nothing `shouldThrow` (== EmptyChunks "RunnableGenerator")

sequenceSpec :: Spec
sequenceSpec = describe "runnableSequence" $ do
  let chain = sequenceToValue (runnableSequence (addOne :| [timesTwo]))
  it "composes add-one then times-two to 4 on 1 and [4, 6, 8] on [1, 2, 3]" $ do
    invoke chain (number 1) Nothing `shouldReturn` number 4
    batch chain (map number [1, 2, 3]) Nothing `shouldReturn` map number [4, 6, 8]
  it "flattens two sequences into the left first, left middle, right first and middle, and right last" $ do
    let named n = intLambda n id
        left = runnableSequence (named "a" :| [named "b", named "c"])
        right = runnableSequence (named "d" :| [named "e", named "f"])
        joined = left <> right
    runnableName (sequenceFirst joined) `shouldBe` "a"
    map runnableName (sequenceMiddle joined) `shouldBe` ["b", "c", "d", "e"]
    runnableName (sequenceLast joined) `shouldBe` "f"
    map runnableName (toList (sequenceSteps joined)) `shouldBe` ["a", "b", "c", "d", "e", "f"]
  it "batches each step once over every input, in order" $ do
    calls <- newIORef []
    let spy =
          addOne
            { runnableBatch = \pairs mode -> do
                modifyIORef' calls (map fst pairs :)
                runnableBatch addOne pairs mode
            }
        spied = sequenceToValue (runnableSequence (spy :| [timesTwo]))
    batch spied (map number [1, 2, 3]) Nothing `shouldReturn` map number [4, 6, 8]
    readIORef calls `shouldReturn` [map number [1, 2, 3]]
  it "keeps a failed input at its position and runs the others through every step" $ do
    let failOnTwo = intLambdaIO "fail_on_two" (\x -> if x == 2 then throwIO (ValueError "two") else pure x)
        chain' = sequenceToValue (runnableSequence (failOnTwo :| [timesTwo]))
    results <- batchResults chain' (map number [1, 2, 3]) Nothing
    length results `shouldBe` 3
    case results of
      [BatchOk a, BatchFailed b, BatchOk c] -> do
        (a, c) `shouldBe` (number 2, number 6)
        fromException b `shouldBe` Just (ValueError "two")
      _ -> expectationFailure ("unexpected results: " <> show results)
  it "streams a sequence by piping the transform of each step into the next" $ do
    let fanOut = runnableGenerator (\input _ -> do
          values <- streamToList input
          streamOfList (concat [[v, v] | v <- values]))
        piped = sequenceToValue (runnableSequence (addOne :| [fanOut]))
    (stream piped (number 1) Nothing >>= streamToList) `shouldReturn` [number 2, number 2]
    invoke piped (number 1) Nothing `shouldReturn` number 4

eachSpec :: Spec
eachSpec = describe "runnableEach" $ do
  it "maps the splitting runnable over the tuple (a, b; c) to [[a, b], [c]]" $
    invoke (runnableEach splitter) (toJSON ["a, b" :: Text, "c"]) Nothing
      `shouldReturn` toJSON [["a", "b"], ["c" :: Text]]
  it "maps the mapping twice over nested elements" $
    invoke (runnableEach (runnableEach splitter)) (toJSON [["a, b", "c"], ["c, e" :: Text]]) Nothing
      `shouldReturn` toJSON [[["a", "b"], ["c"]], [["c", "e" :: Text]]]
  it "invokes the elements through the bound runnable's batch, once, under the concurrency limit" $ do
    calls <- newIORef (0 :: Int)
    (wrap, peak) <- inFlightCounter
    let counted = intLambdaIO "counted" (wrap . pure)
        spy =
          counted
            { runnableBatch = \pairs mode -> do
                modifyIORef' calls (+ 1)
                runnableBatch counted pairs mode
            }
        config = defaultRunnableConfig {rcMaxConcurrency = Just 2}
    outputs <- within (invoke (runnableEach spy) (toJSON [1 .. 6 :: Int]) (Just config))
    outputs `shouldBe` toJSON [1 .. 6 :: Int]
    readIORef calls `shouldReturn` 1
    peak >>= (`shouldSatisfy` (<= 2))
  it "refuses an input that is not a list with NotASequence" $
    invoke (runnableEach splitter) (String "a") Nothing `shouldThrow` (== NotASequence)

parallelSpec :: Spec
parallelSpec = describe "runnableParallel" $ do
  it "runs mul_2 and mul_5 on the same input 1 and returns {mul_2: 2, mul_5: 5}" $ do
    let parallel = runnableParallel [("mul_2", intLambda "mul_2" (* 2)), ("mul_5", intLambda "mul_5" (* 5))]
    invoke parallel (number 1) Nothing `shouldReturn` object ["mul_2" .= (2 :: Int), "mul_5" .= (5 :: Int)]
    runnableName parallel `shouldBe` "RunnableParallel<mul_2,mul_5>"
  it "returns an empty map for an empty parallel map" $
    invoke (runnableParallel []) (number 1) Nothing `shouldReturn` object []
  it "runs its entries concurrently" $ do
    left <- newEmptyMVar
    right <- newEmptyMVar
    let meet mine theirs = intLambdaIO "meet" (\x -> putMVar mine () >> takeMVar theirs >> pure x)
        parallel = runnableParallel [("a", meet left right), ("b", meet right left)]
    within (invoke parallel (number 1) Nothing) `shouldReturn` object ["a" .= (1 :: Int), "b" .= (1 :: Int)]
  it "raises the failure of the first failed entry in entry order" $ do
    let failing message = intLambdaIO "failing" (\_ -> throwIO (ValueError message))
        parallel = runnableParallel [("a", addOne), ("b", failing "b"), ("c", failing "c")]
    invoke parallel (number 1) Nothing `shouldThrow` (== ValueError "b")
  it "streams one key per chunk and sums the chunks back to the three final outputs" $ do
    let parallel =
          runnableParallel
            [ ("origin", runnablePassthrough)
            , ("first", yielding (map String ["a", "b", "c"]))
            , ("second", yielding (map String ["x", "y"]))
            ]
    chunks <- stream parallel (String "in") Nothing >>= streamToList
    length chunks `shouldBe` 6
    map (\case Object fields -> KeyMap.size fields; _ -> 0) chunks `shouldBe` replicate 6 1
    let summed = foldl (\acc chunk -> either (const acc) id (addValues acc chunk)) (object []) chunks
    summed `shouldBe` object ["origin" .= ("in" :: Text), "first" .= ("abc" :: Text), "second" .= ("xy" :: Text)]
  it "emits the chunk of a fast entry before a slow entry finishes" $ do
    gate <- newEmptyMVar
    let slow = intLambdaIO "slow" (\x -> takeMVar gate >> pure x)
        parallel = runnableParallel [("fast", runnablePassthrough), ("slow", slow)]
    output <- stream parallel (number 1) Nothing
    within (streamNext output) `shouldReturn` Just (object ["fast" .= (1 :: Int)])
    putMVar gate ()
    within (streamToList output) `shouldReturn` [object ["slow" .= (1 :: Int)]]

coerceSpec :: Spec
coerceSpec = describe "coerceToRunnable" $ do
  it "coerces a map of runnables into one parallel step of a sequence" $ do
    let mapped = coerceToRunnable (Map.fromList [("double" :: Text, timesTwo), ("square", intLambda "square" (\x -> x * x))])
        chain = runnableSequence (addOne :| [mapped])
    runnableName (sequenceLast chain) `shouldBe` "RunnableParallel<double,square>"
    invoke (sequenceToValue chain) (number 2) Nothing
      `shouldReturn` object ["double" .= (6 :: Int), "square" .= (9 :: Int)]
  it "coerces a callable into a runnable that runs it on the input" $
    invoke (coerceToRunnable ((+ 1) :: Int -> Int)) (number 1) Nothing `shouldReturn` number 2
  it "coerces a generator function into a generator that adds up its chunks" $ do
    let generator = coerceGenerator (\_ -> streamOfList [String "a", String "b"])
    invoke generator Null Nothing `shouldReturn` String "ab"

bindingSpec :: Spec
bindingSpec = describe "bind and withConfig" $ do
  let plusN args = runnableLambda (\_ _ -> pure (Number (3 + boundN args))) :: ValueRunnable
      boundN args = case Map.lookup "n" args of
        Just (Number n) -> n
        _ -> 0
  it "passes the bound n = 1 to 3 + n and streams the single chunk 4" $ do
    let bound' = bindingRunnable (bind (Map.fromList [("n", number 1)]) (mkBinding plusN))
    invoke bound' (object []) Nothing `shouldReturn` number 4
    (stream bound' (object []) Nothing >>= streamToList) `shouldReturn` [number 4]
  it "merges two binds so the later stop wins and one and hello survive" $ do
    let once = bind (Map.fromList [("stop", toJSON ["Thought:" :: Text]), ("one", String "two")]) (mkBinding plusN)
        twice = bind (Map.fromList [("stop", toJSON ["Observation:" :: Text]), ("hello", String "world")]) once
        single = bind (Map.fromList [("stop", toJSON ["Observation:" :: Text]), ("one", String "two"), ("hello", String "world")]) (mkBinding plusN)
    bindingArgs twice `shouldBe` bindingArgs single
  it "merges a bound configuration with the call configuration, combining tags and metadata and letting the later scalar win" $ do
    (runnable, seen) <- probe
    let boundConfig = defaultRunnableConfig {rcTags = ["bound"], rcMetadata = Map.fromList [("a", number 1)], rcRecursionLimit = Just 5}
        bound' = bindingRunnable (withConfig boundConfig (bound runnable))
        callConfig = defaultRunnableConfig {rcTags = ["call"], rcMetadata = Map.fromList [("b", number 2)]}
    _ <- invoke bound' (number 1) (Just callConfig)
    _ <- invoke bound' (number 1) (Just callConfig {rcRecursionLimit = Just 25})
    configs <- seen
    length configs `shouldBe` 2
    map rcTags configs `shouldBe` replicate 2 ["bound", "call"]
    map rcMetadata configs `shouldBe` replicate 2 (Map.fromList [("a", number 1), ("b", number 2)])
    map configRecursionLimit configs `shouldBe` [5, 25]
  it "reports a bound runnable under the name of the underlying runnable" $ do
    (handler, events) <- recorder "binding-recorder"
    let bound' = bindingRunnable (bind (Map.fromList [("n", number 1)]) (mkBinding (withName "add_n" . plusN)))
    _ <- invoke bound' (object []) (Just (handlersConfig [handler]))
    map startName . chainStarts <$> events `shouldReturn` [Just "add_n"]
    runnableName bound' `shouldBe` "add_n"

valuesSpec :: Spec
valuesSpec = describe "the chunk + and the text helpers" $ do
  it "adds three object chunks and rebuilds one object" $ do
    let chunks =
          [ object ["chat" .= object ["content" .= ("i" :: Text)]]
          , object ["chat" .= object ["content" .= ("'m a chatbot" :: Text)]]
          , object ["llm" .= ("i'm a textbot" :: Text)]
          ]
    foldl (\acc chunk -> acc >>= (`addValues` chunk)) (Right (object [])) chunks
      `shouldBe` Right (object ["chat" .= object ["content" .= ("i'm a chatbot" :: Text)], "llm" .= ("i'm a textbot" :: Text)])
  it "takes the right value for a key whose left value is null and keeps the left for a null right value" $ do
    addValues (object ["data" .= Null]) (object ["data" .= (1 :: Int)]) `shouldBe` Right (object ["data" .= (1 :: Int)])
    addValues (object ["data" .= (1 :: Int)]) (object ["data" .= Null]) `shouldBe` Right (object ["data" .= (1 :: Int)])
  it "adds shared numbers, strings and arrays recursively" $
    addValues
      (object ["count" .= (1 :: Int), "text" .= ("a" :: Text), "items" .= ([1, 2] :: [Int])])
      (object ["count" .= (2 :: Int), "text" .= ("b" :: Text), "items" .= ([3] :: [Int])])
      `shouldBe` Right (object ["count" .= (3 :: Int), "text" .= ("ab" :: Text), "items" .= ([1, 2, 3] :: [Int])])
  it "fails with IncompatibleChunks on incompatible values" $
    addValues (object ["count" .= (1 :: Int)]) (object ["count" .= ("some_string" :: Text)])
      `shouldBe` Left (IncompatibleChunks "Cannot add incompatible types for key \"count\": 'number' and 'string'.")
  it "indents the lines after the first one with the width of the prefix" $ do
    indentLinesAfterFirst "line 1\nline 2\nline 3" "1" `shouldBe` "line 1\n line 2\n line 3"
    indentLinesAfterFirst "line 1\nline 2\nline 3" "ax" `shouldBe` "line 1\n  line 2\n  line 3"
    indentLinesAfterFirst "only" "1" `shouldBe` "only"
  it "names a node after the part of its identifier after the last colon" $ do
    nodeNameFrom "ask_question" `shouldBe` "ask_question"
    nodeNameFrom "sub:a:b" `shouldBe` "b"

propertySpec :: Spec
propertySpec = describe "properties" $ do
  it "a batch returns one output per input, in input order, under any concurrency limit" $
    property $ \(inputs :: [Int]) (limit :: Maybe (Positive Int)) -> ioProperty $ do
      let config = defaultRunnableConfig {rcMaxConcurrency = getPositive <$> limit}
      outputs <- batch (intLambda "add_one" (+ 1)) (map (number . fromIntegral) inputs) (Just config)
      pure (outputs === map (number . fromIntegral . (+ 1)) inputs)
  it "the default transform of text chunks streams their concatenation" $
    property $ \(pieces :: [String]) -> ioProperty $ do
      let identity = runnableLambda (\value _ -> pure value) :: ValueRunnable
      source <- streamOfList (map (String . Text.pack) pieces)
      chunks <- transform identity source Nothing >>= streamToList
      pure (chunks === [String (Text.pack (concat pieces)) | not (null pieces)])
  it "a sequence of add-k steps adds the sum of the ks" $
    property $ \(first :: NonNegative Int) (rest :: [NonNegative Int]) (x :: Int) -> ioProperty $ do
      let step (NonNegative k) = intLambda "add" (+ k)
          chain = sequenceToValue (runnableSequence (step first :| map step rest))
      output <- invoke chain (number (fromIntegral x)) Nothing
      pure (output === number (fromIntegral (x + sum (map getNonNegative (first : rest)))))
  it "flattening keeps every step in order" $
    property $ \(Positive leftCount) (Positive rightCount) ->
      let names prefix count = [Text.pack (prefix <> show i) | i <- [1 .. count :: Int]]
          make prefix count = runnableSequence (intLambda (Text.pack (prefix <> "1")) id :| map (`intLambda` id) (drop 1 (names prefix count)))
          joined = make "l" leftCount <> make "r" rightCount
       in map runnableName (toList (sequenceSteps joined)) === names "l" leftCount <> names "r" rightCount
  it "a parallel map returns exactly the keys of its entries" $
    property $ \(keys :: [Int]) -> ioProperty $ do
      let entries = [(Text.pack ("k" <> show k), addOne) | k <- keys]
      output <- invoke (runnableParallel entries) (number 1) Nothing
      pure $ case output of
        Object fields -> sort (map Key.toText (KeyMap.keys fields)) === sort (Map.keys (Map.fromList entries))
        _ -> property False
