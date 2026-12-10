-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--

-- | The standard output tracer.
--
-- It prints the name of each run and the child runs of an agent to standard
-- output.
module LangChain.Core.Tracers.StdOut
  ( elapsed
  , renderJson
  , breadcrumbs
  ) where

import Data.Aeson (Value)
import Data.Aeson.Encode.Pretty (Config (..), Indent (..), defConfig, encodePrettyToTextBuilder')
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Builder (toLazyText)
import Data.Time.Clock (nominalDiffTimeToSeconds)
import LangChain.Core.Tracers.Schemas (Run (..), runElapsed, runTypeToken)
import Text.Printf (printf)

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
