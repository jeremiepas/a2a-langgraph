{-# LANGUAGE OverloadedStrings #-}

-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The record of a stream event and its data.
--
-- A standard event carries its event name, run name, run identifier, parent
-- identifiers (root to immediate parent), tags, metadata and a data value; a
-- custom event carries @on_custom_event@ and free-form data. A field that is
-- absent from the data is absent from the JSON record, not null; only a
-- tool-call identifier that is explicitly absent is written as null. The chunk
-- is a message chunk, a text or a JSON value.
module LangChain.Core.Tracers.Stream.Schema
  ( EventValue (..)
  , ToolCallRef (..)
  , EventData (..)
  , emptyEventData
  , StreamEvent (..)
  , eventValueJSON
  , eventDataJSON
  , streamEventJSON
  ) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key (Key)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Text (Text)

-- | A value carried by an event: an LLM streams text, a chat model streams a
-- message chunk and a chain streams an arbitrary JSON value. Messages and
-- message chunks are held in their serialized JSON form.
data EventValue
  = EventJson Value
  | EventText Text
  | EventMessage Value
  | EventMessageChunk Value
  deriving (Eq, Show)

-- | The tool-call identifier of an event's data: absent from the record, present
-- with a null value, or present with an identifier.
data ToolCallRef
  = ToolCallAbsent
  | ToolCallNull
  | ToolCallId Text
  deriving (Eq, Show)

-- | The data of a standard event. An absent field is absent from the record,
-- not null.
data EventData = EventData
  { edInput :: Maybe EventValue
  , edOutput :: Maybe EventValue
  , edChunk :: Maybe EventValue
  , edError :: Maybe EventValue
  , edToolCallId :: ToolCallRef
  }
  deriving (Eq, Show)

-- | Event data with every field absent.
emptyEventData :: EventData
emptyEventData = EventData Nothing Nothing Nothing Nothing ToolCallAbsent

-- | A stream event: a standard event of a run, or a custom event dispatched by a
-- run.
data StreamEvent
  = StandardEvent
      { seEvent :: Text
      -- ^ The event name, such as @on_chain_start@.
      , seName :: Text
      -- ^ The name of the run.
      , seRunId :: Text
      , seParentIds :: [Text]
      -- ^ From the root to the immediate parent; empty for a root.
      , seTags :: [Text]
      , seMetadata :: Map Text Value
      , seData :: EventData
      }
  | CustomEvent
      { ceName :: Text
      -- ^ The caller-chosen name; the event name is @on_custom_event@.
      , ceRunId :: Text
      , ceParentIds :: [Text]
      , ceTags :: [Text]
      , ceMetadata :: Map Text Value
      , ceData :: Value
      }
  deriving (Eq, Show)

-- | The JSON form of an event value.
eventValueJSON :: EventValue -> Value
eventValueJSON v = case v of
  EventJson j -> j
  EventText t -> String t
  EventMessage j -> j
  EventMessageChunk j -> j

-- | The JSON object of event data, omitting every absent field.
eventDataJSON :: EventData -> Value
eventDataJSON d =
  object . catMaybes $
    [ field "input" (edInput d)
    , field "output" (edOutput d)
    , field "chunk" (edChunk d)
    , field "error" (edError d)
    , case edToolCallId d of
        ToolCallAbsent -> Nothing
        ToolCallNull -> Just ("tool_call_id" .= Null)
        ToolCallId t -> Just ("tool_call_id" .= t)
    ]
  where
    field :: Key -> Maybe EventValue -> Maybe (Key, Value)
    field k = fmap (\x -> k .= eventValueJSON x)

-- | The JSON object of a stream event.
streamEventJSON :: StreamEvent -> Value
streamEventJSON e = case e of
  StandardEvent {} ->
    object
      [ "event" .= seEvent e
      , "name" .= seName e
      , "run_id" .= seRunId e
      , "parent_ids" .= seParentIds e
      , "tags" .= seTags e
      , "metadata" .= toJSON (seMetadata e)
      , "data" .= eventDataJSON (seData e)
      ]
  CustomEvent {} ->
    object
      [ "event" .= ("on_custom_event" :: Text)
      , "name" .= ceName e
      , "run_id" .= ceRunId e
      , "parent_ids" .= ceParentIds e
      , "tags" .= ceTags e
      , "metadata" .= toJSON (ceMetadata e)
      , "data" .= ceData e
      ]
