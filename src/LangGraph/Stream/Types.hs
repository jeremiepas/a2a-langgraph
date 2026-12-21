-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- Permission is hereby granted, free of charge, to any person obtaining a copy
-- of this software and associated documentation files, to deal in the software
-- without restriction, subject to the conditions of the MIT License: the above
-- copyright notice and this permission notice shall be included in all copies
-- or substantial portions of the software. The software is provided "as is",
-- without warranty of any kind.
--
-- | Stream parts, the protocol event envelope and the transformer contract.
module LangGraph.Stream.Types
  ( Namespace (..)
  , StreamPart (..)
  , PartPayload (..)
  , MessageChunk (..)
  , partMode
  ) where

import Data.Map (Map)
import Data.Text (Text)
import LangGraph.Types (Interrupt, StreamMode (..), Value)

-- | The path of a subgraph below the root, one text segment per level. The
-- root namespace is empty.
newtype Namespace = Namespace
  { namespaceSegments :: [Text]
  -- ^ The segments of the path, outermost first.
  }
  deriving stock (Eq, Ord, Show)

-- | One message item of the @messages@ mode: either a streamed chunk of an LLM
-- call or a whole message returned by a node.
data MessageChunk
  = -- | A chunk of a streaming LLM call, as a JSON value.
    MessageDelta Value
  | -- | A finalized message, as a JSON value.
    MessageWhole Value
  deriving stock (Eq, Show)

-- | The payload of a part, one case per stream mode.
data PartPayload
  = -- | A whole-state snapshot, with the interrupts of that step.
    PayloadValues Value [Interrupt]
  | -- | A map from node name to the update that node returned.
    PayloadUpdates (Map Text Value)
  | -- | A message chunk with its metadata.
    PayloadMessages MessageChunk Value
  | -- | An arbitrary payload written through the stream writer.
    PayloadCustom Value
  | -- | A checkpoint in the format of a state snapshot.
    PayloadCheckpoints Value
  | -- | A task start or task result payload.
    PayloadTasks Value
  | -- | A debug step envelope.
    PayloadDebug Value
  | -- | A tool-call event payload.
    PayloadTools Value
  deriving stock (Eq, Show)

-- | A typed part of a run: its namespace and its payload. The mode is the one
-- of the payload, see 'partMode'.
data StreamPart = StreamPart
  { partNamespace :: Namespace
  -- ^ The subgraph path the part was produced in.
  , partPayload :: PartPayload
  -- ^ The payload of the part.
  }
  deriving stock (Eq, Show)

-- | The stream mode of a part, determined by its payload.
partMode :: StreamPart -> StreamMode
partMode part = case partPayload part of
  PayloadValues _ _ -> StreamValues
  PayloadUpdates _ -> StreamUpdates
  PayloadMessages _ _ -> StreamMessages
  PayloadCustom _ -> StreamCustom
  PayloadCheckpoints _ -> StreamCheckpoints
  PayloadTasks _ -> StreamTasks
  PayloadDebug _ -> StreamDebug
  PayloadTools _ -> StreamTools
