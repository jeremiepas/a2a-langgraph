{-# LANGUAGE ViewPatterns #-}

module LangGraph.FuncSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef, newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import LangGraph.Func
import LangGraph.Graph.Branch (endNode, startNode)
import LangGraph.Pregel.Call
  ( Call (..)
  , CallFn
  , Task (..)
  , TaskOptions (..)
  , awaitFuture
  , callTaskWith
  , mkTask
  , newFuture
  , runTaskAttempt
  , taskIdentifier
  , taskOptions
  )
import LangGraph.Pregel.Node (Node (..), NodeResult (..), adaptNodeResult)
import LangGraph.Types (Value)
import LangGraph.Types.Config (defaultRunConfig)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

-- | Run the node once on the given channel values and apply its writers to
-- each update it returns.
invoke :: Node -> [(Text, Value)] -> IO ()
invoke node values = do
  results <- adaptNodeResult node (Map.fromList values) defaultRunConfig
  mapM_ apply results
  where
    apply (NodeUpdate v) = mapM_ (\w -> w v defaultRunConfig) (nodeWriters node)
    apply _ = pure ()

-- | A call function standing in for the loop: it runs each called task in a
-- future and appends the update @{identifier: result}@ to the stream once the
-- task finishes.
streamingCall :: IORef [Value] -> CallFn
streamingCall stream c = newFuture $ do
  result <- runTaskAttempt (callTask c) (callInput c)
  atomicModifyIORef' stream (\xs -> (xs ++ [update (taskIdentifier (callTask c)) result], ()))
  pure result

-- | A one-key stream update.
update :: Text -> Value -> Value
update name value = object [Key.fromText name .= value]

-- | The text of a JSON string, or the empty text.
str :: Value -> Text
str (Aeson.String t) = t
str _ = ""

-- | The field of a JSON object, or @null@.
field :: Text -> Value -> Value
field name (Aeson.Object o) = fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText name) o)
field _ _ = Aeson.Null

spec :: Spec
spec = describe "LangGraph.Func" $ do
  it "without a checkpointer previous is always absent" $ do
    written <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i ->
            pure . EntrypointReturn $
              object
                [ "current" .= entrypointInput i
                , "previous" .= entrypointPrevious i
                ]
        input = object ["a" .= ("1" :: Text)]
        expected = object ["current" .= input, "previous" .= Aeson.Null]
        run = do
          writeIORef written []
          invoke node [(startNode, input)]
          readIORef written
    -- Two invocations with no value on the previous channel.
    first <- run
    second <- run
    lookup endNode first `shouldBe` Just expected
    lookup endNode second `shouldBe` Just expected
    nodeTriggers node `shouldBe` [startNode]

  it "with a checkpointer previous is the last saved value" $ do
    written <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i ->
            pure . EntrypointReturn $
              object
                [ "current" .= entrypointInput i
                , "previous" .= entrypointPrevious i
                ]
        -- One invocation of the same thread: the checkpointer feeds the value
        -- saved on 'previousChannel' by the last invocation, if any.
        run input saved = do
          writeIORef written []
          invoke node ([(startNode, input)] ++ [(previousChannel, s) | Just s <- [saved]])
          readIORef written
        in1 = object ["a" .= ("1" :: Text)]
        in2 = object ["a" .= ("2" :: Text)]
        out1 = object ["current" .= in1, "previous" .= Aeson.Null]
        out2 = object ["current" .= in2, "previous" .= out1]
    first <- run in1 Nothing
    second <- run in2 (lookup previousChannel first)
    lookup endNode first `shouldBe` Just out1
    lookup previousChannel first `shouldBe` Just out1
    lookup endNode second `shouldBe` Just out2

  it "a generator is refused" $ do
    let result =
          checkedEntrypoint
            (FunctionShape {shapeIsGenerator = True, shapeParameterCount = 1})
            (entrypointOptions "ep")
            (\_ -> pure ())
            (pure . EntrypointReturn . entrypointInput)
    either Just (const Nothing) result `shouldBe` Just EntrypointGeneratorNotSupported
    maybe "" show (either Just (const Nothing) result)
      `shouldBe` "Generators are not supported in the functional API."

  it "a function with no parameter is refused" $ do
    let result =
          checkedEntrypoint
            (FunctionShape {shapeIsGenerator = False, shapeParameterCount = 0})
            (entrypointOptions "ep")
            (\_ -> pure ())
            (pure . EntrypointReturn . entrypointInput)
    either Just (const Nothing) result `shouldBe` Just EntrypointNoParameter

  it "the returned value and the saved value differ" $ do
    written <- newIORef []
    seen <- newIORef []
    let sink ws = modifyIORef written (++ ws)
        node =
          newEntrypoint (entrypointOptions "ep") sink $ \i -> do
            let previous = case entrypointPrevious i of
                  Just (Aeson.Array a) -> toList a
                  _ -> []
                msg = entrypointInput i
            modifyIORef seen (++ [entrypointPrevious i])
            pure
              EntrypointFinal
                { finalValue = Aeson.toJSON (length previous)
                , finalSave = Aeson.toJSON (previous ++ [msg])
                }
        run msg saved = do
          writeIORef written []
          invoke node ([(startNode, Aeson.String msg)] ++ [(previousChannel, s) | Just s <- [saved]])
          readIORef written
    first <- run "hello" Nothing
    second <- run "goodbye" (lookup previousChannel first)
    third <- run "definitely" (lookup previousChannel second)
    map (lookup endNode) [first, second, third]
      `shouldBe` [Just (Aeson.toJSON (0 :: Int)), Just (Aeson.toJSON (1 :: Int)), Just (Aeson.toJSON (2 :: Int))]
    seenPrevious <- readIORef seen
    seenPrevious
      `shouldBe` [ Nothing
                 , Just (Aeson.toJSON ["hello" :: Text])
                 , Just (Aeson.toJSON ["hello", "goodbye" :: Text])
                 ]

  it "futures feed the next task" $ do
    stream <- newIORef []
    written <- newIORef []
    let callFn = Just (streamingCall stream)
        foo = mkTask "foo" $ \v ->
          pure (Aeson.toJSON [str (field "a" v) <> "foo", "bar"])
        bar = mkTask "bar" $ \v -> case v of
          Aeson.Array (toList -> [a, b]) ->
            pure (object ["a" .= (str a <> str b), "c" .= ("bark" :: Text)])
          _ -> pure Aeson.Null
        baz = mkTask "baz" $ \v ->
          pure (object ["a" .= (str (field "a" v) <> "baz"), "c" .= ("something else" :: Text)])
        node =
          newEntrypoint (entrypointOptions "graph") (\ws -> modifyIORef written (++ ws)) $ \i -> do
            r1 <- callTaskWith callFn foo (entrypointInput i) >>= awaitFuture
            r2 <- callTaskWith callFn bar r1 >>= awaitFuture
            r3 <- callTaskWith callFn baz r2 >>= awaitFuture
            pure (EntrypointReturn r3)
        final = object ["a" .= ("0foobarbaz" :: Text), "c" .= ("something else" :: Text)]
    invoke node [(startNode, object ["a" .= ("0" :: Text)])]
    readIORef stream
      `shouldReturn` [ update "foo" (Aeson.toJSON ["0foo" :: Text, "bar"])
                     , update "bar" (object ["a" .= ("0foobar" :: Text), "c" .= ("bark" :: Text)])
                     , update "baz" final
                     ]
    lookup endNode <$> readIORef written `shouldReturn` Just final

  it "a task calls another task" $ do
    stream <- newIORef []
    let callFn = Just (streamingCall stream)
        inner = mkTask "inner" $ \v -> pure (Aeson.String (str v <> "-inner"))
        outer = mkTask "outer" $ \v -> do
          r <- callTaskWith callFn inner v >>= awaitFuture
          pure (Aeson.String (str r <> "-outer"))
    result <- callTaskWith callFn outer (Aeson.String "x") >>= awaitFuture
    result `shouldBe` Aeson.String "x-inner-outer"
    readIORef stream
      `shouldReturn` [ update "inner" (Aeson.String "x-inner")
                     , update "outer" (Aeson.String "x-inner-outer")
                     ]

  it "a task name is used in the stream" $ do
    stream <- newIORef []
    let callFn = Just (streamingCall stream)
        foo =
          (mkTask "foo" pure) {taskOpts = taskOptions {taskName = Just "custom_foo"}}
        node =
          newEntrypoint (entrypointOptions "graph") (\_ -> pure ()) $ \i ->
            EntrypointReturn <$> (callTaskWith callFn foo (entrypointInput i) >>= awaitFuture)
    invoke node [(startNode, Aeson.String "foo")]
    updates <- readIORef stream
    updates `shouldBe` [update "custom_foo" (Aeson.String "foo")]
    any (\u -> field "foo" u /= Aeson.Null) updates `shouldBe` False
