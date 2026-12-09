-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The file callback handler.
--
-- 'fileHandler' opens a file when it is created, in the mode the caller gives
-- with UTF-8 encoding, and answers a 'FileCallbackHandler' that writes the
-- progress messages of the console handler to it. The chain start, chain end,
-- agent action, agent finish, tool end and text messages are the texts of
-- 'LangChain.Core.Callbacks.StdOut', written without the colour codes. The
-- handle is closed by 'fileHandlerClose' and by 'withFileHandler' on every exit
-- path; a write after the close fails with 'FileNotOpen'.
module LangChain.Core.Callbacks.File
  ( fileHandler
  -- ^ Open a file and build the callback handler that writes a run to it.
  , FileCallbackHandler (..)
  -- ^ A handler that owns the file it writes its progress messages to.
  , withFileHandler
  -- ^ Run a body with a file handler and close the file on every exit path.
  ) where

import Control.Exception (bracket, throwIO)
import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Input (printText)
import System.IO (IOMode, hClose, hSetEncoding, openFile, utf8)

-- | A callback handler that owns the file it writes a run to.
--
-- The file is already open when the record is built. 'fileCallback' is the
-- handler to give to a callback manager, 'fileHandlerClose' closes the file and
-- is safe to call more than once, and 'fileHandlerClosed' tells whether the
-- file has been closed.
data FileCallbackHandler = FileCallbackHandler
  { fileHandlerPath :: FilePath
  -- ^ The path of the file the handler writes to.
  , fileCallback :: CallbackHandler
  -- ^ The callback handler that writes the progress messages to the file.
  , fileHandlerClose :: IO ()
  -- ^ Close the file, doing nothing when it is already closed.
  , fileHandlerClosed :: IO Bool
  -- ^ Whether the file has been closed.
  }

-- | Open a file and build the callback handler that writes a run to it.
--
-- The file is opened immediately in the given mode with UTF-8 encoding. The
-- colour argument is accepted for the Python API but the file handler writes
-- the console texts without the colour codes. The handler is named
-- @FileCallbackHandler@ and handles every event category.
fileHandler :: FilePath -> IOMode -> Maybe Text -> IO FileCallbackHandler
fileHandler path mode _color = do
  handle <- openFile path mode
  hSetEncoding handle utf8
  handleRef <- newIORef (Just handle)
  let close = do
        maybeHandle <- atomicModifyIORef' handleRef (\current -> (Nothing, current))
        mapM_ hClose maybeHandle
      closed = isNothing <$> readIORef handleRef
      write text end = do
        current <- readIORef handleRef
        case current of
          Nothing -> throwIO FileNotOpen
          Just outputHandle -> printText outputHandle Nothing text end
      handler =
        CallbackHandler
          { handlerName = "FileCallbackHandler"
          , handlerIgnore = defaultHandlerIgnore
          , handlerRaiseError = False
          , handlerOn = writeEvent write
          }
  pure
    FileCallbackHandler
      { fileHandlerPath = path
      , fileCallback = handler
      , fileHandlerClose = close
      , fileHandlerClosed = closed
      }

-- | Run a body with a file handler and close the file on every exit path.
--
-- The handler is built by 'fileHandler' with the given path, mode and colour.
-- The file is closed when the body returns normally and when it raises, so a
-- write after the body fails with 'FileNotOpen'.
withFileHandler :: FilePath -> IOMode -> Maybe Text -> (FileCallbackHandler -> IO a) -> IO a
withFileHandler path mode color action =
  bracket (fileHandler path mode color) fileHandlerClose action

-- | Write the events the console handler reports to the file.
--
-- The other events have no file message and leave the file unchanged.
writeEvent :: (Text -> Text -> IO ()) -> CallbackEvent -> IO ()
writeEvent write = \case
  EvChainStart meta serialized _ ->
    write
      ("\n\n> Entering new " <> chainName meta serialized <> " chain...")
      "\n"
  EvChainEnd {} -> write "\n> Finished chain." "\n"
  EvAgentAction _ action -> write (agentLog action) ""
  EvAgentFinish _ finish -> write (agentLog finish) "\n"
  EvToolEnd meta output -> do
    let (outputText, observationPrefix, llmPrefix) = toolEndParts meta output
    maybe
      (pure ())
      (\prefix -> write ("\n" <> prefix) "")
      observationPrefix
    write outputText ""
    maybe
      (pure ())
      (\prefix -> write ("\n" <> prefix) "")
      llmPrefix
  EvText _ text -> write text ""
  _ -> pure ()

-- | The name of a chain start, in the Python order.
--
-- The @name@ value the event carries wins, then the name of the serialized
-- chain, then the last element of the serialized identifier, then
-- @\<unknown>@.
chainName :: EventMeta -> Value -> Text
chainName meta serialized =
  case metadataText nameKeys meta of
    Just name -> name
    Nothing -> maybe "<unknown>" id (serializedChainName serialized)

-- | The metadata keys that give a chain its name.
nameKeys :: [Text]
nameKeys = ["name", "run_name", "runName"]

-- | The name carried by a serialized chain, when it has one.
serializedChainName :: Value -> Maybe Text
serializedChainName (Object fields) =
  case objectText ["name"] (Object fields) of
    Just name -> Just name
    Nothing -> case KeyMap.lookup "id" fields of
      Just (Array identifiers) ->
        case reverse (toList identifiers) of
          [] -> Nothing
          lastIdentifier : _ -> Just (renderValue lastIdentifier)
      _ -> Nothing
serializedChainName (String name) = Just name
serializedChainName _ = Nothing

-- | The text an agent action or an agent finish logs.
--
-- The log field of the record wins; a bare text value is its own log, and any
-- other value is rendered as its JSON text.
agentLog :: Value -> Text
agentLog (String text) = text
agentLog value@(Object fields) =
  case objectText ["log"] (Object fields) of
    Just entry -> entry
    Nothing -> renderValue value
agentLog value = renderValue value

-- | The output text of a tool end and its two prefixes.
--
-- The output is the @output@ field of a wrapper object or the whole value. The
-- observation prefix and the LLM prefix come from the metadata of the run
-- first and from the wrapper object afterwards.
toolEndParts :: EventMeta -> Value -> (Text, Maybe Text, Maybe Text)
toolEndParts meta output =
  (outputText, observationPrefix, llmPrefix)
  where
    outputText =
      case objectText outputKeys output of
        Just text -> text
        Nothing -> renderValue output
    observationPrefix =
      firstJust
        [ metadataText observationKeys meta
        , objectText observationKeys output
        ]
    llmPrefix =
      firstJust
        [ metadataText llmKeys meta
        , objectText llmKeys output
        ]

-- | The keys that hold the output of a tool event wrapper.
outputKeys :: [Text]
outputKeys = ["output"]

-- | The keys that hold the observation prefix of a tool end.
observationKeys :: [Text]
observationKeys = ["observation_prefix", "observationPrefix", "observation"]

-- | The keys that hold the LLM prefix of a tool end.
llmKeys :: [Text]
llmKeys = ["llm_prefix", "llmPrefix", "llm"]

-- | The first text value of the metadata under one of the given keys.
metadataText :: [Text] -> EventMeta -> Maybe Text
metadataText keys meta = firstJust (map keyText keys)
  where
    keyText key = case Map.lookup key (eventMetadata meta) of
      Just value -> Just (renderValue value)
      Nothing -> Nothing

-- | The first text value of an object under one of the given keys.
objectText :: [Text] -> Value -> Maybe Text
objectText keys (Object fields) = firstJust (map keyText keys)
  where
    keyText key = case KeyMap.lookup (Key.fromText key) fields of
      Just value -> Just (renderValue value)
      Nothing -> Nothing
objectText _ _ = Nothing

-- | The first value of a list of optional values.
firstJust :: [Maybe a] -> Maybe a
firstJust = listToMaybe . mapMaybe id

-- | Render a JSON value as the text the file handler prints.
--
-- A text value is printed as is; every other value is printed as its JSON
-- text.
renderValue :: Value -> Text
renderValue (String text) = text
renderValue value =
  TextEncoding.decodeUtf8
    (LazyByteString.toStrict (encode value))
