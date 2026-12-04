-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The data model of the Agent2Agent (A2A) protocol.
module Network.A2A.Types
  ( -- * Task state
    TaskState (..)
  , taskStateName
  , taskStateFromName
  , isTerminal
  , isInterrupted

    -- * Parts
  , Part (..)
  , PartContent (..)
  , textPart
  , dataPart
  , urlPart
  , rawPart
  , partsText

    -- * Role
  , Role (..)
  , roleName
  ) where

import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value, withObject, (.:?))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Network.A2A.Internal.Json

-- | The state of a task, as named by the protocol.
data TaskState
  = -- | The state the protocol reserves for an unset value.
    TaskStateUnspecified
  | -- | The task has been submitted but has not started.
    TaskSubmitted
  | -- | The task is being worked on.
    TaskWorking
  | -- | The task has finished successfully.
    TaskCompleted
  | -- | The task has failed.
    TaskFailed
  | -- | The task has been canceled.
    TaskCanceled
  | -- | The task waits for the caller to provide input.
    TaskInputRequired
  | -- | The task has been rejected.
    TaskRejected
  | -- | The task waits for the caller to authenticate.
    TaskAuthRequired
  deriving stock (Eq, Show)

-- | The protocol name of a task state, such as @TASK_STATE_WORKING@.
taskStateName :: TaskState -> Text
taskStateName = \case
  TaskStateUnspecified -> "TASK_STATE_UNSPECIFIED"
  TaskSubmitted -> "TASK_STATE_SUBMITTED"
  TaskWorking -> "TASK_STATE_WORKING"
  TaskCompleted -> "TASK_STATE_COMPLETED"
  TaskFailed -> "TASK_STATE_FAILED"
  TaskCanceled -> "TASK_STATE_CANCELED"
  TaskInputRequired -> "TASK_STATE_INPUT_REQUIRED"
  TaskRejected -> "TASK_STATE_REJECTED"
  TaskAuthRequired -> "TASK_STATE_AUTH_REQUIRED"

-- | The task state a protocol name stands for, or 'Nothing' when the name is not one the protocol
-- defines. An unknown name is refused rather than read as 'TaskStateUnspecified'.
taskStateFromName :: Text -> Maybe TaskState
taskStateFromName = \case
  "TASK_STATE_UNSPECIFIED" -> Just TaskStateUnspecified
  "TASK_STATE_SUBMITTED" -> Just TaskSubmitted
  "TASK_STATE_WORKING" -> Just TaskWorking
  "TASK_STATE_COMPLETED" -> Just TaskCompleted
  "TASK_STATE_FAILED" -> Just TaskFailed
  "TASK_STATE_CANCELED" -> Just TaskCanceled
  "TASK_STATE_INPUT_REQUIRED" -> Just TaskInputRequired
  "TASK_STATE_REJECTED" -> Just TaskRejected
  "TASK_STATE_AUTH_REQUIRED" -> Just TaskAuthRequired
  _ -> Nothing

-- | Whether a task in this state has finished: completed, failed, canceled and rejected are
-- terminal, and every other state is not.
isTerminal :: TaskState -> Bool
isTerminal = \case
  TaskCompleted -> True
  TaskFailed -> True
  TaskCanceled -> True
  TaskRejected -> True
  _ -> False

-- | Whether a task in this state waits for the caller: input-required and auth-required are
-- interrupted, and every other state is not.
isInterrupted :: TaskState -> Bool
isInterrupted = \case
  TaskInputRequired -> True
  TaskAuthRequired -> True
  _ -> False

-- | The role of the sender of a message, as named by the protocol.
data Role
  = -- | The role the protocol reserves for an unset value.
    RoleUnspecified
  | -- | The caller, the user of the agent.
    RoleUser
  | -- | The agent.
    RoleAgent
  deriving stock (Eq, Show)

-- | The protocol name of a role, such as @ROLE_USER@.
roleName :: Role -> Text
roleName = \case
  RoleUnspecified -> "ROLE_UNSPECIFIED"
  RoleUser -> "ROLE_USER"
  RoleAgent -> "ROLE_AGENT"

-- | What a part holds: exactly one of a text, bytes, an address, or a JSON value.
data PartContent
  = -- | A text.
    PartText Text
  | -- | The bytes of a file, sent in base64.
    PartRaw ByteString
  | -- | The address of a file.
    PartUrl Text
  | -- | Any JSON value.
    PartData Value
  deriving stock (Eq, Show)

-- | One piece of a message or of an artifact.
data Part = Part
  { partContent :: PartContent
  -- ^ The content the part holds.
  , partMetadata :: Maybe Object
  -- ^ Metadata of the part, kept as the JSON it was received as.
  , partFilename :: Maybe Text
  -- ^ The name of the file the part holds.
  , partMediaType :: Maybe Text
  -- ^ The media type of the content, for example @text/plain@ or @image/png@.
  }
  deriving stock (Eq, Show)

-- | A part that holds a text and nothing else.
textPart :: Text -> Part
textPart text = Part (PartText text) Nothing Nothing Nothing

-- | A part that holds a JSON value, with the media type @application/json@.
dataPart :: Value -> Part
dataPart value = Part (PartData value) Nothing Nothing (Just "application/json")

-- | A part that points to a file by its address.
urlPart :: Text -> Part
urlPart url = Part (PartUrl url) Nothing Nothing Nothing

-- | A part that holds the bytes of a file, with its media type.
rawPart :: Text -> ByteString -> Part
rawPart mediaType bytes = Part (PartRaw bytes) Nothing Nothing (Just mediaType)

-- | The texts of the parts, one per line. Parts that hold something else are left out.
partsText :: [Part] -> Text
partsText parts = T.intercalate "\n" [text | Part {partContent = PartText text} <- parts]

instance ToJSON Part where
  toJSON part =
    objectOf
      [ content
      , "metadata" .=? partMetadata part
      , "filename" .=? partFilename part
      , "mediaType" .=? partMediaType part
      ]
    where
      content = case partContent part of
        PartText text -> "text" .=! text
        PartRaw bytes -> "raw" .=! decodeUtf8 (Base64.encode bytes)
        PartUrl url -> "url" .=! url
        PartData value -> "data" .=! value

instance FromJSON Part where
  parseJSON = withObject "Part" $ \o -> do
    content <- case (KM.lookup "text" o, KM.lookup "raw" o, KM.lookup "url" o, KM.lookup "data" o) of
      (Just text, _, _, _) -> PartText <$> parseJSON text
      (_, Just raw, _, _) -> PartRaw <$> (parseJSON raw >>= fromBase64)
      (_, _, Just url, _) -> PartUrl <$> parseJSON url
      (_, _, _, Just value) -> pure (PartData value)
      _ -> fail "a part holds none of text, raw, url and data"
    Part content <$> o .:? "metadata" <*> optTextField o "filename" <*> optTextField o "mediaType"
    where
      -- Both alphabets of base64 are read, with or without padding.
      fromBase64 text =
        let standard = T.map (\c -> case c of '-' -> '+'; '_' -> '/'; other -> other) text
            padded = standard <> T.replicate ((4 - T.length standard `mod` 4) `mod` 4) "="
         in either (\problem -> fail ("raw is not base64: " <> problem)) pure (Base64.decode (encodeUtf8 padded))
