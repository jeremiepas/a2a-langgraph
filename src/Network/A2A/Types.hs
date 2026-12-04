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

    -- * Messages
  , Message (..)
  , messageText
  , newMessage
  , newId

    -- * Tasks
  , Task (..)
  , TaskStatus (..)
  , taskText

    -- * Timestamps
  , formatTimestamp
  , parseTimestamp

    -- * Artifacts
  , Artifact (..)
  , artifactOf

    -- * Stream events
  , TaskStatusUpdateEvent (..)
  , TaskArtifactUpdateEvent (..)
  , StreamResponse (..)
  ) where

import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), withObject, withText, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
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

instance ToJSON TaskState where
  toJSON = String . taskStateName

instance FromJSON TaskState where
  parseJSON = withText "TaskState" $ \name ->
    case taskStateFromName name of
      Just state -> pure state
      Nothing -> fail ("unknown task state: " <> T.unpack name)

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

instance ToJSON Role where
  toJSON = String . roleName

instance FromJSON Role where
  parseJSON = withText "Role" $ \name ->
    case name of
      "ROLE_UNSPECIFIED" -> pure RoleUnspecified
      "ROLE_USER" -> pure RoleUser
      "ROLE_AGENT" -> pure RoleAgent
      _ -> fail ("unknown role: " <> T.unpack name)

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

-- | One message of a conversation.
data Message = Message
  { messageId :: Text
  -- ^ Chosen by whoever wrote the message.
  , messageContextId :: Maybe Text
  -- ^ The conversation the message belongs to.
  , messageTaskId :: Maybe Text
  -- ^ The task the message continues.
  , messageRole :: Role
  -- ^ Who wrote the message.
  , messageParts :: [Part]
  -- ^ The content of the message.
  , messageMetadata :: Maybe Object
  -- ^ Metadata of the message, kept as the JSON it was received as.
  , messageExtensions :: [Text]
  -- ^ The extension URIs the message uses.
  , messageReferenceTaskIds :: [Text]
  -- ^ The tasks the message refers to.
  }
  deriving stock (Eq, Show)

-- | The texts of the parts of a message, one per line. Parts that hold something else are left out.
messageText :: Message -> Text
messageText = partsText . messageParts

-- | A new identifier for a task, a message or a context: a random UUID.
newId :: IO Text
newId = UUID.toText <$> UUID.nextRandom

-- | A message with a new identifier, outside any task and any conversation.
newMessage :: Role -> [Part] -> IO Message
newMessage role parts = do
  identifier <- newId
  pure
    Message
      { messageId = identifier
      , messageContextId = Nothing
      , messageTaskId = Nothing
      , messageRole = role
      , messageParts = parts
      , messageMetadata = Nothing
      , messageExtensions = []
      , messageReferenceTaskIds = []
      }

instance ToJSON Message where
  toJSON message =
    objectOf
      [ "messageId" .=! messageId message
      , "contextId" .=? messageContextId message
      , "taskId" .=? messageTaskId message
      , "role" .=! messageRole message
      , "parts" .=! messageParts message
      , "metadata" .=? messageMetadata message
      , "extensions" .=* messageExtensions message
      , "referenceTaskIds" .=* messageReferenceTaskIds message
      ]

instance FromJSON Message where
  parseJSON = withObject "Message" $ \o ->
    Message
      <$> o .: "messageId"
      <*> optTextField o "contextId"
      <*> optTextField o "taskId"
      <*> o .: "role"
      <*> listField o "parts"
      <*> o .:? "metadata"
      <*> listField o "extensions"
      <*> listField o "referenceTaskIds"

-- | The state of a task, with what the agent says about it and when it was reached.
data TaskStatus = TaskStatus
  { statusState :: TaskState
  -- ^ The state the task is in; required.
  , statusMessage :: Maybe Message
  -- ^ An optional message that explains the status.
  , statusTimestamp :: Maybe UTCTime
  -- ^ When the state was reached.
  }
  deriving stock (Eq, Show)

instance ToJSON TaskStatus where
  toJSON status =
    objectOf
      [ "state" .=! statusState status
      , "message" .=? statusMessage status
      , "timestamp" .=? (formatTimestamp <$> statusTimestamp status)
      ]

instance FromJSON TaskStatus where
  parseJSON = withObject "TaskStatus" $ \o -> do
    state <- o .: "state"
    message <- o .:? "message"
    rawTimestamp <- o .:? "timestamp"
    timestamp <- traverse parseStatusTimestamp rawTimestamp
    pure (TaskStatus state message timestamp)
    where
      parseStatusTimestamp text =
        case parseTimestamp text of
          Just time -> pure time
          Nothing -> fail ("timestamp is not a protocol timestamp: " <> T.unpack text)

-- | A timestamp of the protocol: UTC, milliseconds, the suffix @Z@.
formatTimestamp :: UTCTime -> Text
formatTimestamp time =
  T.pack
    ( formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" time
        <> "."
        <> fraction time
        <> "Z"
    )
  where
    fraction moment =
      let digits = case formatTime defaultTimeLocale "%Q" moment of
            '.':rest -> rest
            other -> other
       in take 3 (digits <> "000")

-- | A timestamp written as the protocol writes it, or 'Nothing' when the text is not one.
parseTimestamp :: Text -> Maybe UTCTime
parseTimestamp text =
  parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (T.unpack text)

-- | Something an agent produced for a task.
data Artifact = Artifact
  { artifactId :: Text
  -- ^ Unique within its task; required.
  , artifactName :: Maybe Text
  -- ^ An optional name.
  , artifactDescription :: Maybe Text
  -- ^ An optional description.
  , artifactParts :: [Part]
  -- ^ The content of the artifact; required.
  , artifactMetadata :: Maybe Object
  -- ^ Metadata of the artifact, kept as the JSON it was received as.
  , artifactExtensions :: [Text]
  -- ^ The extension URIs the artifact uses.
  }
  deriving stock (Eq, Show)

-- | An artifact with an identifier and parts, and nothing else.
artifactOf :: Text -> [Part] -> Artifact
artifactOf identifier parts = Artifact identifier Nothing Nothing parts Nothing []

instance ToJSON Artifact where
  toJSON artifact =
    objectOf
      [ "artifactId" .=! artifactId artifact
      , "name" .=? artifactName artifact
      , "description" .=? artifactDescription artifact
      , "parts" .=! artifactParts artifact
      , "metadata" .=? artifactMetadata artifact
      , "extensions" .=* artifactExtensions artifact
      ]

instance FromJSON Artifact where
  parseJSON = withObject "Artifact" $ \o ->
    Artifact
      <$> o .: "artifactId"
      <*> optTextField o "name"
      <*> optTextField o "description"
      <*> o .: "parts"
      <*> o .:? "metadata"
      <*> listField o "extensions"

-- | A unit of work an agent does for a client.
data Task = Task
  { taskId :: Text
  -- ^ Chosen by the agent; required.
  , taskContextId :: Maybe Text
  -- ^ The conversation the task belongs to.
  , taskStatus :: TaskStatus
  -- ^ The state of the task; required.
  , taskArtifacts :: Maybe [Artifact]
  -- ^ The artifacts of the task, or 'Nothing' when the member was absent.
  , taskHistory :: Maybe [Message]
  -- ^ The messages of the task, oldest first, or 'Nothing' when the member was absent.
  , taskMetadata :: Maybe Object
  -- ^ Metadata of the task, kept as the JSON it was received as.
  }
  deriving stock (Eq, Show)

-- | The texts of the parts of the artifacts of a task, one per line.
taskText :: Task -> Text
taskText = partsText . concatMap artifactParts . maybe [] id . taskArtifacts

instance ToJSON Task where
  toJSON task =
    objectOf
      [ "id" .=! taskId task
      , "contextId" .=? taskContextId task
      , "status" .=! taskStatus task
      , "artifacts" .=? taskArtifacts task
      , "history" .=? taskHistory task
      , "metadata" .=? taskMetadata task
      ]

instance FromJSON Task where
  parseJSON = withObject "Task" $ \o ->
    Task
      <$> o .: "id"
      <*> optTextField o "contextId"
      <*> o .: "status"
      <*> o .:? "artifacts"
      <*> o .:? "history"
      <*> o .:? "metadata"

-- | A status update of a task, as sent in a stream.
data TaskStatusUpdateEvent = TaskStatusUpdateEvent
  { statusUpdateTaskId :: Text
  -- ^ The task the update belongs to; required.
  , statusUpdateContextId :: Text
  -- ^ The conversation the task belongs to; required.
  , statusUpdateStatus :: TaskStatus
  -- ^ The state the task has reached; required.
  , statusUpdateMetadata :: Maybe Object
  -- ^ Metadata of the update, kept as the JSON it was received as.
  }
  deriving stock (Eq, Show)

instance ToJSON TaskStatusUpdateEvent where
  toJSON event =
    objectOf
      [ "taskId" .=! statusUpdateTaskId event
      , "contextId" .=! statusUpdateContextId event
      , "status" .=! statusUpdateStatus event
      , "metadata" .=? statusUpdateMetadata event
      ]

instance FromJSON TaskStatusUpdateEvent where
  parseJSON = withObject "TaskStatusUpdateEvent" $ \o ->
    TaskStatusUpdateEvent
      <$> o .: "taskId"
      <*> o .: "contextId"
      <*> o .: "status"
      <*> o .:? "metadata"

-- | An artifact update of a task, as sent in a stream.
data TaskArtifactUpdateEvent = TaskArtifactUpdateEvent
  { artifactUpdateTaskId :: Text
  -- ^ The task the update belongs to; required.
  , artifactUpdateContextId :: Text
  -- ^ The conversation the task belongs to; required.
  , artifactUpdateArtifact :: Artifact
  -- ^ The artifact, or the part of it added to the artifact already sent; required.
  , artifactUpdateAppend :: Bool
  -- ^ The parts are added to the artifact of the same identifier instead of replacing it.
  , artifactUpdateLastChunk :: Bool
  -- ^ Nothing more will be added to this artifact.
  , artifactUpdateMetadata :: Maybe Object
  -- ^ Metadata of the update, kept as the JSON it was received as.
  }
  deriving stock (Eq, Show)

instance ToJSON TaskArtifactUpdateEvent where
  toJSON event =
    objectOf
      [ "taskId" .=! artifactUpdateTaskId event
      , "contextId" .=! artifactUpdateContextId event
      , "artifact" .=! artifactUpdateArtifact event
      , flagField "append" (artifactUpdateAppend event)
      , flagField "lastChunk" (artifactUpdateLastChunk event)
      , "metadata" .=? artifactUpdateMetadata event
      ]

instance FromJSON TaskArtifactUpdateEvent where
  parseJSON = withObject "TaskArtifactUpdateEvent" $ \o ->
    TaskArtifactUpdateEvent
      <$> o .: "taskId"
      <*> o .: "contextId"
      <*> o .: "artifact"
      <*> boolField o "append"
      <*> boolField o "lastChunk"
      <*> o .:? "metadata"

-- | One element of a stream: exactly one of a task, a direct message, a status update and an
-- artifact update. A document that holds several of them is read as the first that is present.
data StreamResponse
  = -- | The task itself, at the start of a stream.
    StreamTask Task
  | -- | The direct message an agent answered with.
    StreamMessage Message
  | -- | A status update of a task.
    StreamStatusUpdate TaskStatusUpdateEvent
  | -- | An artifact update of a task.
    StreamArtifactUpdate TaskArtifactUpdateEvent
  deriving stock (Eq, Show)

instance ToJSON StreamResponse where
  toJSON = \case
    StreamTask task -> objectOf ["task" .=! task]
    StreamMessage message -> objectOf ["message" .=! message]
    StreamStatusUpdate event -> objectOf ["statusUpdate" .=! event]
    StreamArtifactUpdate event -> objectOf ["artifactUpdate" .=! event]

instance FromJSON StreamResponse where
  parseJSON = withObject "StreamResponse" $ \o ->
    case (KM.lookup "task" o, KM.lookup "message" o, KM.lookup "statusUpdate" o, KM.lookup "artifactUpdate" o) of
      (Just task, _, _, _) -> StreamTask <$> parseJSON task
      (_, Just message, _, _) -> StreamMessage <$> parseJSON message
      (_, _, Just event, _) -> StreamStatusUpdate <$> parseJSON event
      (_, _, _, Just event) -> StreamArtifactUpdate <$> parseJSON event
      _ -> fail "a stream response holds none of task, message, statusUpdate and artifactUpdate"
