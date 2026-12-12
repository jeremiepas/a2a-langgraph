-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | The message history of a runnable and the options that configure it.
--
-- Holds 'MessageHistory', the read/write/clear interface of a conversation store,
-- and 'HistoryOptions', the fields that drive how a runnable wraps a
-- 'MessageHistory' into a conversation-aware step. The message type is generic,
-- so this module builds before 'LangChain.Core.Messages' is part of the change;
-- a concrete store is instantiated over its message type once that module exists
-- (or over 'Data.Aeson.Value' for the value-based runnables).
module LangChain.Core.Runnables.History
  ( -- * A conversation store
    MessageHistory (..)
  , -- * The options of a history-wrapped runnable
    HistoryOptions (..)
  , defaultHistoryOptions
  , -- * The history-wrapped runnable
    runnableWithMessageHistory
  , -- * Messages as values
    humanMessage
  , aiMessage
  ) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import LangChain.Core.Runnables.Base (Runnable (..), ValueRunnable, invoke)
import LangChain.Core.Runnables.Config (Error (..), RunnableConfig (..))
import System.IO.Unsafe (unsafePerformIO)

-- | The read/write/clear interface of a conversation store.
--
-- A 'MessageHistory' holds the messages of one conversation and exposes three
-- operations: read the stored messages, append new messages, and clear the store.
-- The message type 'm' is generic so this module does not depend on
-- 'LangChain.Core.Messages', which is not part of this change; a concrete store
-- is built over an in-memory list, a database, or any other persistence, with
-- 'm' the type of its messages.
data MessageHistory m = MessageHistory
  { -- | Read the stored messages, in the order they were added.
    historyMessages :: IO [m]
  , -- | Append the messages to the store.
    historyAddMessages :: [m] -> IO ()
  , -- | Clear the store, removing every stored message.
    historyClear :: IO ()
  }

-- | The options that configure how a runnable wraps a 'MessageHistory' into a
-- conversation-aware step.
data HistoryOptions = HistoryOptions
  { -- | The configuration field that names the session, by default "session_id".
    historySessionField :: Text
  , -- | The configuration fields, by identifier, read from the configurable
    -- configuration and passed to the history factory.
    historyFields :: [Text]
  , -- | The key of the input that holds the new messages, when the input is a map.
    historyInputKey :: Maybe Text
  , -- | The key of the output that holds the new messages, when the output is a map.
    historyOutputKey :: Maybe Text
  , -- | The key of the input that holds the historical messages, when the input is
    -- a map and the history is placed under a separate key.
    historyMessagesKey :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The default options: the session is named by @session_id@, and no input,
-- output or history key is set.
defaultHistoryOptions :: HistoryOptions
defaultHistoryOptions =
  HistoryOptions
    { historySessionField = "session_id"
    , historyFields = ["session_id"]
    , historyInputKey = Nothing
    , historyOutputKey = Nothing
    , historyMessagesKey = Nothing
    }

-- | A human message as a value: an object with the type @human@ and its content.
humanMessage :: Text -> Value
humanMessage content = object ["type" .= ("human" :: Text), "content" .= content]

-- | An AI message as a value: an object with the type @ai@ and its content.
aiMessage :: Text -> Value
aiMessage content = object ["type" .= ("ai" :: Text), "content" .= content]

-- | Wrap a runnable so that a conversation is read before the call and written
-- after it.
--
-- The factory receives the values of the declared fields ('historyFields', read
-- from the metadata of the configuration) and returns the 'MessageHistory' of the
-- session; a missing field fails with a message listing the missing keys and an
-- example configuration. The stored messages are loaded and either placed under
-- the 'historyMessagesKey' of the input map or prepended to the input messages,
-- which are read from the input (a string is a human message, a message is a
-- one-element list, a list is itself; a map is read at the 'historyInputKey', its
-- only key, or @input@). After a successful call the input messages (without the
-- stored history) and the output messages are appended to the store; a string
-- output is an AI message, a message a one-element list, and a map is read at the
-- 'historyOutputKey', its only key, or @output@. A failing call writes nothing.
runnableWithMessageHistory ::
  HistoryOptions ->
  ([(Text, Text)] -> IO (MessageHistory Value)) ->
  ValueRunnable ->
  ValueRunnable
runnableWithMessageHistory opts factory inner =
  Runnable
    { run = Nothing
    , step = \input config -> unsafePerformIO (historyStep input config)
    , stream = Nothing
    , customBatch = Nothing
    }
  where
    historyStep :: Value -> RunnableConfig () -> IO (Either Error Value)
    historyStep input config =
      case (fieldValues config, inputMessages opts input) of
        (Left err, _) -> pure (Left err)
        (_, Left err) -> pure (Left err)
        (Right values, Right newMessages) -> do
          store <- factory values
          stored <- historyMessages store
          case wrapInput stored newMessages of
            Left err -> pure (Left err)
            Right wrapped -> case invoke inner config wrapped of
              Left err -> pure (Left err)
              Right output -> case outputMessages opts output of
                Left err -> pure (Left err)
                Right outMessages -> do
                  historyAddMessages store (newMessages ++ outMessages)
                  pure (Right output)
      where
        wrapInput :: [Value] -> [Value] -> Either Error Value
        wrapInput stored newMessages = case historyMessagesKey opts of
          Nothing -> Right (toJSON (stored ++ newMessages))
          Just key -> case input of
            Object m -> Right (Object (KeyMap.insert (Key.fromText key) (toJSON stored) m))
            _ -> Left (Error "A history key requires the input to be a dict.")

    fieldValues :: RunnableConfig () -> Either Error [(Text, Text)]
    fieldValues config =
      let fields = historyFields opts
          found = [(f, v) | f <- fields, Just v <- [lookup f (metadata config)]]
          missing = [f | f <- fields, f `notElem` map fst found]
          exampleInput = case historyInputKey opts of
            Nothing -> "{None: " <> pyString "foo" <> "}"
            Just key -> pyDict [(key, "foo")]
          exampleConfigurable = pyDict [(f, "[your-value-here]") | f <- sort missing]
      in if null missing
           then Right found
           else
             Left
               ( Error
                   ( "Missing keys "
                       <> pyList (sort missing)
                       <> " in config['configurable'] "
                       <> "Expected keys are "
                       <> pyList (sort fields)
                       <> ".When using via .invoke() or .stream(), pass in a config; "
                       <> "e.g., chain.invoke("
                       <> exampleInput
                       <> ", "
                       <> "{"
                       <> pyString "configurable"
                       <> ": "
                       <> exampleConfigurable
                       <> "}"
                       <> ")"
                   )
               )

-- | The Python representation of a string: single-quoted.
pyString :: Text -> Text
pyString s = "'" <> s <> "'"

-- | The Python representation of a list of strings.
pyList :: [Text] -> Text
pyList xs = "[" <> T.intercalate ", " (map pyString xs) <> "]"

-- | The Python representation of a dict of strings to strings.
pyDict :: [(Text, Text)] -> Text
pyDict pairs =
  "{"
  <> T.intercalate ", " (map (\(k, v) -> pyString k <> ": " <> pyString v) pairs)
  <> "}"

-- | The messages of a value: a string is a human message, a message object a
-- one-element list, and an array itself. The text of a string is wrapped with
-- the given constructor.
toMessages :: (Text -> Value) -> Value -> Either Error [Value]
toMessages fromText value = case value of
  String t -> Right [fromText t]
  Object _ -> Right [value]
  Array items -> Right (toList items)
  _ -> Left (Error "Expected a string, a message or a list of messages.")

-- | The value at the key of a map, the only key of a map, or the default key.
mapEntry :: Maybe Text -> Text -> Value -> Either Error Value
mapEntry configured fallback (Object m) =
  case (configured, KeyMap.toList m) of
    (Just key, _) -> look key
    (Nothing, [(_, v)]) -> Right v
    (Nothing, _) -> look fallback
  where
    look key = maybe (Left (Error ("Missing key " <> key <> " in the dict."))) Right (KeyMap.lookup (Key.fromText key) m)
mapEntry _ _ value = Right value

-- | The input messages of an input value; a map is read at its message key.
inputMessages :: HistoryOptions -> Value -> Either Error [Value]
inputMessages opts input = case input of
  Object o | not (isMessage o) -> mapEntry (historyInputKey opts) "input" input >>= toMessages humanMessage
  _ -> toMessages humanMessage input

-- | The output messages of an output value; a map is read at its message key.
outputMessages :: HistoryOptions -> Value -> Either Error [Value]
outputMessages opts output = case output of
  Object o | not (isMessage o) -> mapEntry (historyOutputKey opts) "output" output >>= toMessages aiMessage
  _ -> toMessages aiMessage output

-- | Whether a map is a message object, with a type and a content.
isMessage :: KeyMap.KeyMap Value -> Bool
isMessage o = KeyMap.member "type" o && KeyMap.member "content" o
