-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The message history of a runnable, following @RunnableWithMessageHistory@
-- of @runnables/history.py@.
--
-- A t'MessageHistory' reads, appends and clears the 'Message's of one
-- conversation. 'runnableWithMessageHistory' wraps a value runnable so that the
-- conversation is read before the call and written after it. The store comes
-- from a factory that receives the declared configurable values of the call
-- (by default @session_id@), read from 'rcConfigurable'. Messages cross the
-- value boundary of the wrapped runnable in their Python JSON form
-- ('messageToValue' and 'messageFromValue').
--
-- Python deprecates this wrapper in favour of LangGraph's own persistence; the
-- port keeps it without the warning.
module LangChain.Core.Runnables.History
  ( MessageHistory (..)
  , inMemoryHistory
  , HistoryOptions (..)
  , defaultHistoryOptions
  , runnableWithMessageHistory
  ) where

import Control.Exception (throwIO)
import Control.Monad (forM)
import Data.Aeson (Value (..), toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import LangChain.Core.Callbacks.Config (RunnableConfig (..))
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , humanMessage
  , messageFromValue
  , messageToValue
  )
import LangChain.Core.Runnables.Base (childConfig, mkRunnable, withChainRun)
import LangChain.Core.Runnables.Types
  ( Runnable (..)
  , RunnablesError (..)
  , ValueRunnable
  )

-- | The store of one conversation.
data MessageHistory = MessageHistory
  { historyMessages :: IO [Message]
  -- ^ Read the stored messages, oldest first.
  , historyAddMessages :: [Message] -> IO ()
  -- ^ Append messages to the store.
  , historyClear :: IO ()
  -- ^ Remove every stored message.
  }

-- | A store kept in memory, empty at first.
inMemoryHistory :: IO MessageHistory
inMemoryHistory = do
  ref <- newIORef []
  pure
    MessageHistory
      { historyMessages = readIORef ref
      , historyAddMessages = \messages -> atomicModifyIORef' ref (\stored -> (stored <> messages, ()))
      , historyClear = writeIORef ref []
      }

-- | How the wrapper reads the configuration, the input and the output.
data HistoryOptions = HistoryOptions
  { historyFields :: [Text]
  -- ^ The configurable keys passed to the history factory; @["session_id"]@
  -- by default.
  , historyInputKey :: Maybe Text
  -- ^ The key of a map input that holds the new messages.
  , historyOutputKey :: Maybe Text
  -- ^ The key of a map output that holds the output messages.
  , historyMessagesKey :: Maybe Text
  -- ^ The key under which the stored messages are given to the wrapped
  -- runnable, when they are not prepended to the input messages.
  }
  deriving stock (Eq, Show)

-- | The options of Python's defaults: the factory takes @session_id@ and no
-- key is set.
defaultHistoryOptions :: HistoryOptions
defaultHistoryOptions =
  HistoryOptions
    { historyFields = ["session_id"]
    , historyInputKey = Nothing
    , historyOutputKey = Nothing
    , historyMessagesKey = Nothing
    }

-- | Wrap a value runnable so that a conversation is read before the call and
-- written after it.
--
-- The wrapper opens one chain run named @RunnableWithMessageHistory@. The
-- factory receives the declared configurable values; a missing one fails with
-- 'MissingHistoryKeys', whose message lists the missing keys and shows an
-- example configuration. The new input messages are read from the input (a
-- string is a human message, a message is a one-element list, a list of
-- messages is itself; a map is read at the input key, at its only key or at
-- @input@). The wrapped runnable then receives:
--
-- * with a history key, the input map with the stored messages under that key;
-- * with an input key only, the input map with that key replaced by the stored
--   messages followed by the new ones;
-- * otherwise, the list of the stored messages followed by the new ones.
--
-- After a successful call the new input messages and the output messages are
-- appended to the store; a string output is an AI message, a message a
-- one-element list, and a map is read at the output key, at its only key or at
-- @output@. A failing call writes nothing.
runnableWithMessageHistory ::
  HistoryOptions ->
  (Map Text Value -> IO MessageHistory) ->
  ValueRunnable ->
  ValueRunnable
runnableWithMessageHistory options factory inner = mkRunnable name call
  where
    name = "RunnableWithMessageHistory"
    call input config = do
      values <- either throwIO pure (factoryValues options config)
      newMessages <- either throwIO pure (inputMessages options input)
      store <- factory values
      stored <- historyMessages store
      wrapped <- either throwIO pure (wrapInput options input stored newMessages)
      withChainRun config name input id $ \run -> do
        output <- runnableInvoke inner wrapped (childConfig run Nothing config)
        outputs <- either throwIO pure (outputMessages options output)
        historyAddMessages store (newMessages <> outputs)
        pure output

-- | The configurable values the factory receives, or the missing-keys failure.
factoryValues :: HistoryOptions -> RunnableConfig -> Either RunnablesError (Map Text Value)
factoryValues options config
  | null missing = Right (Map.fromList found)
  | otherwise =
      Left (MissingHistoryKeys (sort missing) (sort fields) exampleInput)
  where
    fields = historyFields options
    found = [(field, value) | field <- fields, Just value <- [Map.lookup field (rcConfigurable config)]]
    missing = [field | field <- fields, not (isJust (lookup field found))]
    exampleInput = case historyInputKey options of
      Nothing -> "{None: 'foo'}"
      Just key -> "{'" <> key <> "': 'foo'}"

-- | The input the wrapped runnable receives.
wrapInput :: HistoryOptions -> Value -> [Message] -> [Message] -> Either RunnablesError Value
wrapInput options input stored newMessages =
  case (historyMessagesKey options, historyInputKey options, input) of
    (Just key, _, Object fields) -> Right (Object (KeyMap.insert (Key.fromText key) (messagesValue stored) fields))
    (Just _, _, _) -> Left NotAMap
    (Nothing, Just key, Object fields) ->
      Right (Object (KeyMap.insert (Key.fromText key) (messagesValue (stored <> newMessages)) fields))
    (Nothing, Just _, _) -> Left NotAMap
    (Nothing, Nothing, _) -> Right (messagesValue (stored <> newMessages))
  where
    messagesValue messages = toJSON (map messageToValue messages)

-- | The new messages of an input.
inputMessages :: HistoryOptions -> Value -> Either RunnablesError [Message]
inputMessages options = messagesOf (historyInputKey options) "input" human
  where
    human text = MessageHuman (humanMessage (TextContent text))

-- | The messages of an output.
outputMessages :: HistoryOptions -> Value -> Either RunnablesError [Message]
outputMessages options = messagesOf (historyOutputKey options) "output" ai
  where
    ai text = MessageAI (aiMessage (TextContent text))

-- | The messages of a value: a text becomes one message, a message object a
-- one-element list and an array of messages itself; a map that is not a
-- message is read at the given key, at its only key or at the fallback key.
messagesOf :: Maybe Text -> Text -> (Text -> Message) -> Value -> Either RunnablesError [Message]
messagesOf key fallback fromText value = case value of
  String text -> Right [fromText text]
  Array items -> forM (toList items) single
  Object fields
    | Just message <- messageFromValue value -> Right [message]
    | otherwise -> case lookupKey fields of
        Just inner -> messagesOf Nothing fallback fromText inner
        Nothing -> Left (NotMessages ("Expected a message key in " <> keysText fields <> "."))
  _ -> Left (NotMessages "Expected a string, a message or a list of messages.")
  where
    single item = case item of
      String text -> Right (fromText text)
      _ -> maybe (Left (NotMessages "Expected a list of messages.")) Right (messageFromValue item)
    lookupKey fields = case (key, KeyMap.toList fields) of
      (Just name, _) -> KeyMap.lookup (Key.fromText name) fields
      (Nothing, [(_, only)]) -> Just only
      (Nothing, _) -> KeyMap.lookup (Key.fromText fallback) fields
    keysText fields = "{" <> mconcat [Key.toText k <> ";" | k <- KeyMap.keys fields] <> "}"
