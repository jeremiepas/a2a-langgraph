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
-- | The step planner and the write application of the Pregel engine.
module LangGraph.Pregel.Algo
  ( PregelTaskWrites (..)
  , WritesOwner (..)
  , WritesSource (..)
  , TaskKey (..)
  , taskIdentifier
  , taskPathText
  , pullPath
  , pushPath
  , taskNamespace
  ) where

import Crypto.Hash.SHA256 (hash)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.UUID qualified as UUID
import Data.Word (Word32)
import LangGraph.Pregel.Constants
  ( namespaceEnd
  , namespaceSeparator
  , pullChannel
  , pushChannel
  )
import LangGraph.Types (PathSegment (..), Value)

-- | The writes of a task, as 'applyWrites' reads them: the path, the node name,
-- the writes and the channels that triggered the task. It mirrors the Python
-- @PregelTaskWrites@.
data PregelTaskWrites = PregelTaskWrites
  { -- | The path of the task in the graph.
    twPath :: [PathSegment]
  , -- | The name of the node the task runs.
    twName :: Text
  , -- | The writes of the task, in order.
    twWrites :: [(Text, Value)]
  , -- | The channels that triggered the task.
    twTriggers :: [Text]
  }
  deriving stock (Eq, Show)

-- | A value that owns the writes of one task. It mirrors the Python
-- @WritesProtocol@.
class WritesOwner a where
  -- | The path of the task.
  ownerPath :: a -> [PathSegment]

  -- | The name of the node.
  ownerName :: a -> Text

  -- | The writes of the task, in order.
  ownerWrites :: a -> [(Text, Value)]

  -- | The channels that triggered the task.
  ownerTriggers :: a -> [Text]

instance WritesOwner PregelTaskWrites where
  ownerPath = twPath
  ownerName = twName
  ownerWrites = twWrites
  ownerTriggers = twTriggers

-- | Any owner of task writes, hidden behind its class.
data WritesSource = forall a. WritesOwner a => WritesSource a

instance WritesOwner WritesSource where
  ownerPath (WritesSource a) = ownerPath a
  ownerName (WritesSource a) = ownerName a
  ownerWrites (WritesSource a) = ownerWrites a
  ownerTriggers (WritesSource a) = ownerTriggers a

-- | What tells two tasks of the same node and step apart: the trigger names of a
-- pull task, or the index of the @Send@ of a push task.
data TaskKey
  = -- | A pull task, keyed by the names of its trigger channels.
    PullKey [Text]
  | -- | A push task, keyed by the index of its @Send@.
    PushKey Int
  deriving stock (Eq, Show)

-- | The path of a pull task, @[PULL, name]@.
pullPath :: Text -> [PathSegment]
pullPath name = [PathText pullChannel, PathText name]

-- | The path of a push task, @[PUSH, index]@.
pushPath :: Int -> [PathSegment]
pushPath index = [PathText pushChannel, PathInt index]

-- | The text of a task path, as Python @task_path_str@: integers are padded to
-- ten digits so the text sorts like the path, and a nested path is written
-- after a tilde.
taskPathText :: [PathSegment] -> Text
taskPathText = segmentText . PathTuple

segmentText :: PathSegment -> Text
segmentText = \case
  PathText t -> t
  PathInt n -> let s = Text.pack (show n) in Text.replicate (10 - Text.length s) "0" <> s
  PathTuple xs -> "~" <> Text.intercalate ", " (map segmentText xs)

-- | The identifier of a task: a UUID-shaped text computed from the checkpoint
-- identifier, the checkpoint namespace of the parent, the step, the node name
-- and the task key. The same position gives the same identifier. It follows
-- Python @_uuid5_str@, with SHA-256 in place of xxhash.
taskIdentifier :: Text -> Text -> Int -> Text -> TaskKey -> Text
taskIdentifier checkpointId parentNs step name key =
  UUID.toText (UUID.fromWords (word 0) ((word 4 .&. 0xFFFF0FFF) .|. 0x00005000) ((word 8 .&. 0x3FFFFFFF) .|. 0x80000000) (word 12))
  where
    parts = [checkpointId, parentNs, Text.pack (show step), name] <> keyParts
    keyParts = case key of
      PullKey triggers -> pullChannel : triggers
      PushKey index -> [pushChannel, Text.pack (show index)]
    digest :: ByteString
    digest = hash (ByteString.intercalate "\0" (map encodeUtf8 parts))
    -- The big-endian word at a byte offset of the digest; the version 5 and the
    -- variant bits are set on the words that hold bytes 6 and 8.
    word :: Int -> Word32
    word i = ByteString.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0 (ByteString.take 4 (ByteString.drop i digest))

-- | The checkpoint namespace of a task: the parent namespace, the node name and
-- the identifier, joined by the separators of @constants.py@.
taskNamespace :: Text -> Text -> Text -> Text
taskNamespace parentNs name taskId =
  (if Text.null parentNs then "" else parentNs <> namespaceSeparator)
    <> name
    <> namespaceEnd
    <> taskId
