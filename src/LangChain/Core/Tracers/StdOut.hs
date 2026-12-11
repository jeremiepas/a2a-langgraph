-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The standard output tracer.
--
-- It prints the name of each run and the child runs of an agent to standard
-- output.
--
-- Each start, end or error of a run prints its kind and its breadcrumbs (the
-- parent runs, oldest first, then the run itself, each @type:name@) with the
-- inputs, outputs or error as indented JSON.
module LangChain.Core.Tracers.StdOut
  ( functionCallbackHandler
  , consoleCallbackHandler
  , elapsed
  , renderJson
  , breadcrumbs
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text.IO qualified as TextIO
import LangChain.Core.Callbacks.Input (getBoldedText, getColoredText)
import LangChain.Core.Tracers.Base
  ( Tracer
  , TracerHooks (..)
  , coreRunMap
  , defaultTracerHooks
  , newTracerCore
  , newTracerWith
  )
import Data.Aeson.Encode.Pretty (Config (..), Indent (..), defConfig, encodePrettyToTextBuilder')
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Builder (toLazyText)
import Data.Time.Clock (nominalDiffTimeToSeconds)
import LangChain.Core.Tracers.Schemas (Run (..), runElapsed, runTypeToken)
import Text.Printf (printf)

-- | A tracer that passes the text of every start, end and error to a function.
--
-- The first argument is the name of the tracer. A tool end without outputs
-- prints nothing; an LLM start strips the whitespace around each prompt.
functionCallbackHandler :: Text -> (Text -> IO ()) -> IO Tracer
functionCallbackHandler name sink = do
  core <- newTracerCore
  let parentsOf run = go run
        where
          go r = case runParentId r of
            Nothing -> pure []
            Just pid -> do
              runs <- coreRunMap core
              case Map.lookup pid runs of
                Nothing -> pure []
                Just p -> (<> [p]) <$> go p
      -- The parents come out newest first; reverse them for the breadcrumbs.
      crumbsOf run = do
        parents <- parentsOf run
        pure (breadcrumbs (reverse parents) run)
      outputsOf = fromMaybe Null . runOutputs
      errorOf = renderJson . String . fromMaybe "" . runError
      typeText run = case runTypeToken (runType run) of
        t | Text.null t -> t
        t -> Text.toUpper (Text.take 1 t) <> Text.drop 1 t
      generic kind label inputText run = do
        crumbs <- crumbsOf run
        sink $
          getColoredText ("[" <> kind <> "/start]") "green"
            <> " "
            <> getBoldedText ("[" <> crumbs <> "] Entering " <> label run <> " run with input:\n")
            <> inputText run
      genericEnd kind label = \run -> do
        crumbs <- crumbsOf run
        sink $
          getColoredText ("[" <> kind <> "/end]") "blue"
            <> " "
            <> getBoldedText
              ("[" <> crumbs <> "] [" <> elapsed run <> "] Exiting " <> label run <> " run with output:\n")
            <> renderJson (outputsOf run)
      genericError kind label = \run -> do
        crumbs <- crumbsOf run
        sink $
          getColoredText ("[" <> kind <> "/error]") "red"
            <> " "
            <> getBoldedText
              ("[" <> crumbs <> "] [" <> elapsed run <> "] " <> label run <> " run errored with error:\n")
            <> errorOf run
      stripped run = case runInputs run of
        Object o | Just (Array ps) <- KeyMap.lookup "prompts" o ->
          object ["prompts" .= [Text.strip t | String t <- toList ps]]
        v -> v
      toolInput run = case runInputs run of
        Object o | Just (String s) <- KeyMap.lookup "input" o -> "\"" <> Text.strip s <> "\""
        v -> renderJson v
      toolOutput run = case runOutputs run of
        Nothing -> Nothing
        Just (Object o) | Just (String s) <- KeyMap.lookup "output" o -> Just ("\"" <> Text.strip s <> "\"")
        Just (Object o) | Just v <- KeyMap.lookup "output" o -> Just (renderJson v)
        Just v -> Just (renderJson v)
      toolEnd run = case toolOutput run of
        Nothing -> pure ()
        Just text -> do
          crumbs <- crumbsOf run
          sink $
            getColoredText "[tool/end]" "blue"
              <> " "
              <> getBoldedText ("[" <> crumbs <> "] [" <> elapsed run <> "] Exiting Tool run with output:\n")
              <> text
      toolError run = do
        crumbs <- crumbsOf run
        sink $
          getColoredText "[tool/error]" "red"
            <> " "
            <> getBoldedText ("[" <> crumbs <> "] [" <> elapsed run <> "] Tool run errored with error:\n")
            <> fromMaybe "" (runError run)
      llm = const "LLM"
      retriever = const "Retriever"
      hooks =
        (defaultTracerHooks (const (pure ())))
          { onLlmStartRun = generic "llm" llm (renderJson . stripped)
          , onLlmEndRun = genericEnd "llm" llm
          , onLlmErrorRun = genericError "llm" llm
          , onChainStartRun = generic "chain" typeText (renderJson . runInputs)
          , onChainEndRun = genericEnd "chain" typeText
          , onChainErrorRun = genericError "chain" typeText
          , onToolStartRun = generic "tool" (const "Tool") toolInput
          , onToolEndRun = toolEnd
          , onToolErrorRun = toolError
          , onRetrieverStartRun = generic "retriever" retriever (renderJson . runInputs)
          , onRetrieverEndRun = genericEnd "retriever" retriever
          , onRetrieverErrorRun = genericError "retriever" retriever
          }
  pure (newTracerWith name core hooks)

-- | The function tracer that prints to standard output.
consoleCallbackHandler :: IO Tracer
consoleCallbackHandler = functionCallbackHandler "console_callback_handler" TextIO.putStrLn

-- | The elapsed time of a run as text.
--
-- A run that lasted under one second is shown as its whole milliseconds followed
-- by @ms@; any other run is shown as its seconds with two decimals followed by
-- @s@. A run that has not ended gives the empty text.
elapsed :: Run -> Text
elapsed run = case runElapsed run of
  Nothing -> ""
  Just diff
    | seconds < 1 -> Text.pack (printf "%.0fms" (seconds * 1000))
    | otherwise -> Text.pack (printf "%.2fs" seconds)
    where
      seconds = realToFrac (nominalDiffTimeToSeconds diff) :: Double

-- | A value shown as JSON.
--
-- The text has two spaces of indentation and leaves non-ASCII characters
-- unescaped.
renderJson :: Value -> Text
renderJson =
  LazyText.toStrict
    . toLazyText
    . encodePrettyToTextBuilder' defConfig {confIndent = Spaces 2}

-- | The breadcrumbs of a run.
--
-- The parent runs are given from the oldest to the newest; the run itself comes
-- last. Each is written @\<run type\>:\<name\>@ and they are joined by @ > @.
breadcrumbs :: [Run] -> Run -> Text
breadcrumbs parents run =
  Text.intercalate " > " [runTypeToken (runType r) <> ":" <> runName r | r <- parents <> [run]]
