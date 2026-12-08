-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The standard-output callback handler.
--
-- 'stdOutHandler' prints the progress of a run to standard output, following
-- @callbacks/stdout.py@. A chain start prints a blank line and the bold line
-- @> Entering new <name> chain...@, where the name is the @name@ value of the
-- event, else the name of the serialized chain, else the last element of its
-- serialized identifier, else @\<unknown>@. A chain end prints the bold line
-- @> Finished chain.@, an agent action and an agent finish print their log,
-- a tool end prints its output between its observation prefix and its LLM
-- prefix when those are given, and a text event prints its text. The colour
-- given to the handler wraps the agent, tool and text messages; the two chain
-- lines are always bold.
module LangChain.Core.Callbacks.StdOut
  ( stdOutHandler
  -- ^ Build the callback handler that prints a run to standard output.
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , defaultHandlerIgnore
  )
import LangChain.Core.Callbacks.Input (getBoldedText, printText)
import System.IO (stdout)

-- | Build the callback handler that prints a run to standard output.
--
-- The optional colour is the default colour of the agent, tool and text
-- messages; the chain start and chain end lines are always bold. The handler
-- is named @StdOutCallbackHandler@ and handles every event category.
stdOutHandler :: Maybe Text -> CallbackHandler
stdOutHandler color =
  CallbackHandler
    { handlerName = "StdOutCallbackHandler"
    , handlerIgnore = defaultHandlerIgnore
    , handlerRaiseError = False
    , handlerOn = printEvent color
    }

-- | Print the events the console handler reports.
--
-- The other events have no console message and leave standard output
-- unchanged.
printEvent :: Maybe Text -> CallbackEvent -> IO ()
printEvent color event =
  case event of
    EvChainStart meta serialized _ ->
      printText
        stdout
        Nothing
        ( "\n\n"
            <> getBoldedText
              ("> Entering new " <> chainName meta serialized <> " chain...")
        )
        "\n"
    EvChainEnd {} ->
      printText
        stdout
        Nothing
        ("\n" <> getBoldedText "> Finished chain.")
        "\n"
    EvAgentAction _ action ->
      printText stdout color (agentLog action) ""
    EvAgentFinish _ finish ->
      printText stdout color (agentLog finish) "\n"
    EvToolEnd meta output -> do
      let (outputText, observationPrefix, llmPrefix) = toolEndParts meta output
      maybe
        (pure ())
        (\prefix -> printText stdout Nothing ("\n" <> prefix) "")
        observationPrefix
      printText stdout color outputText ""
      maybe
        (pure ())
        (\prefix -> printText stdout Nothing ("\n" <> prefix) "")
        llmPrefix
    EvText _ text ->
      printText stdout color text ""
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

-- | Render a JSON value as the text the console handler prints.
--
-- A text value is printed as is; every other value is printed as its JSON
-- text.
renderValue :: Value -> Text
renderValue (String text) = text
renderValue value =
  TextEncoding.decodeUtf8
    (LazyByteString.toStrict (encode value))
