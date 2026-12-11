{-# LANGUAGE OverloadedStrings #-}

-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | Filters of events and run log entries by run name, type and tag.
--
-- One filter serves the event handler and the log handler, so the two Python
-- spellings of the rule (@_RootEventFilter@ and @include_run@) cannot drift
-- apart. With no include list every run passes; otherwise a run passes when its
-- name, type or one of its tags is included, and an exclusion then removes a
-- run that matches by name, type or tag. A custom event is tested with its own
-- name as its type.
module LangChain.Core.Tracers.Stream.Filter
  ( EventFilter (..)
  , defaultEventFilter
  , includeEvent
  , includeRun
  ) where

import Data.Text (Text)

-- | The include and exclude rules of @_RootEventFilter@ and @include_run@.
-- A 'Nothing' list is not given; the three include lists are joined by @or@
-- and the three exclude lists by @and@ of their negations.
data EventFilter = EventFilter
  { efIncludeNames :: Maybe [Text]
  -- ^ Run names to include.
  , efIncludeTypes :: Maybe [Text]
  -- ^ Run types to include (the name of a custom event for a custom event).
  , efIncludeTags :: Maybe [Text]
  -- ^ Tags to include.
  , efExcludeNames :: Maybe [Text]
  -- ^ Run names to exclude.
  , efExcludeTypes :: Maybe [Text]
  -- ^ Run types to exclude.
  , efExcludeTags :: Maybe [Text]
  -- ^ Tags to exclude.
  }
  deriving (Eq, Show)

-- | The filter that includes every run.
defaultEventFilter :: EventFilter
defaultEventFilter = EventFilter Nothing Nothing Nothing Nothing Nothing Nothing

-- | Whether an event of the given name, type and tags passes the filter.
-- With no include list every run is included; otherwise a run is included when
-- its name, its type or one of its tags is listed. An exclusion then removes a
-- run whose name, type or any tag matches.
includeEvent :: EventFilter -> Text -> Text -> [Text] -> Bool
includeEvent f name typ tags = included && not excluded
  where
    noInclude =
      all isNothing' [efIncludeNames f, efIncludeTypes f, efIncludeTags f]
    isNothing' = maybe True (const False)
    included =
      noInclude
        || maybe False (name `elem`) (efIncludeNames f)
        || maybe False (typ `elem`) (efIncludeTypes f)
        || maybe False (\ts -> any (`elem` ts) tags) (efIncludeTags f)
    excluded =
      maybe False (name `elem`) (efExcludeNames f)
        || maybe False (typ `elem`) (efExcludeTypes f)
        || maybe False (\ts -> any (`elem` ts) tags) (efExcludeTags f)

-- | Whether a run log entry passes the filter. The first argument is 'True'
-- for the root run, which is never an entry; the rest are the name, the type
-- and the tags of the run.
includeRun :: EventFilter -> Bool -> Text -> Text -> [Text] -> Bool
includeRun f isRoot name typ tags = not isRoot && includeEvent f name typ tags
