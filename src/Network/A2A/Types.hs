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
  , trimTask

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

    -- * Sending messages
  , SendMessageConfiguration (..)
  , defaultConfiguration
  , SendMessageRequest (..)
  , sendRequest
  , SendMessageResponse (..)

    -- * Getting, canceling and listing tasks
  , GetTaskRequest (..)
  , CancelTaskRequest (..)
  , SubscribeToTaskRequest (..)
  , ListTasksRequest (..)
  , defaultListTasksRequest
  , ListTasksResponse (..)

    -- * Agent card
  , AgentCard (..)
  , AgentInterface (..)
  , AgentProvider (..)
  , AgentCapabilities (..)
  , noCapabilities
  , AgentExtension (..)
  , AgentSkill (..)
  ) where

import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), withObject, withText, (.!=), (.:), (.:?))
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

-- | A copy of a task trimmed for one caller. Without @includeArtifacts@ the task holds no
-- artifacts. A history length of @0@ leaves the history out entirely, @n@ keeps its last @n@
-- messages, and an absent length keeps every message.
trimTask :: Maybe Int -> Bool -> Task -> Task
trimTask historyLength includeArtifacts task =
  task
    { taskArtifacts = if includeArtifacts then taskArtifacts task else Nothing
    , taskHistory = case historyLength of
        Nothing -> taskHistory task
        Just 0 -> Nothing
        Just n -> fmap (takeLast n) (taskHistory task)
    }
  where
    takeLast n messages
      | n <= 0 = []
      | otherwise = drop (length messages - n) messages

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

-- | How a client wants a message handled.
data SendMessageConfiguration = SendMessageConfiguration
  { configurationAcceptedOutputModes :: [Text]
  -- ^ The media types the client can read.
  , configurationPushNotification :: Maybe Value
  -- ^ A push notification configuration, not interpreted by this library.
  , configurationHistoryLength :: Maybe Int
  -- ^ At most that many of the last messages in the answer; all of them when absent.
  , configurationReturnImmediately :: Bool
  -- ^ Answer as soon as the task exists instead of waiting for it to end or to need input.
  }
  deriving stock (Eq, Show)

-- | Wait for the task, the whole history, any output.
defaultConfiguration :: SendMessageConfiguration
defaultConfiguration = SendMessageConfiguration [] Nothing Nothing False

instance ToJSON SendMessageConfiguration where
  toJSON configuration =
    objectOf
      [ "acceptedOutputModes" .=* configurationAcceptedOutputModes configuration
      , "taskPushNotificationConfig" .=? configurationPushNotification configuration
      , "historyLength" .=? configurationHistoryLength configuration
      , flagField "returnImmediately" (configurationReturnImmediately configuration)
      ]

instance FromJSON SendMessageConfiguration where
  parseJSON = withObject "SendMessageConfiguration" $ \o ->
    SendMessageConfiguration
      <$> listField o "acceptedOutputModes"
      <*> o .:? "taskPushNotificationConfig"
      <*> o .:? "historyLength"
      <*> boolField o "returnImmediately"

-- | The parameters of @SendMessage@ and of @SendStreamingMessage@.
data SendMessageRequest = SendMessageRequest
  { sendTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when the interface names one.
  , sendMessage :: Message
  -- ^ The message to send; required.
  , sendConfiguration :: Maybe SendMessageConfiguration
  -- ^ How to handle the message; the defaults of 'defaultConfiguration' when absent.
  , sendMetadata :: Maybe Object
  -- ^ Metadata of the request, kept as the JSON it was received as.
  }
  deriving stock (Eq, Show)

-- | A request that sends the message with the default configuration.
sendRequest :: Message -> SendMessageRequest
sendRequest message = SendMessageRequest Nothing message Nothing Nothing

instance ToJSON SendMessageRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? sendTenant request
      , "message" .=! sendMessage request
      , "configuration" .=? sendConfiguration request
      , "metadata" .=? sendMetadata request
      ]

instance FromJSON SendMessageRequest where
  parseJSON = withObject "SendMessageRequest" $ \o ->
    SendMessageRequest
      <$> optTextField o "tenant"
      <*> o .: "message"
      <*> o .:? "configuration"
      <*> o .:? "metadata"

-- | The answer to @SendMessage@: a task, or a direct message when the agent tracks no task.
data SendMessageResponse
  = -- | The task the agent created.
    ResponseTask Task
  | -- | The direct message the agent answered with.
    ResponseMessage Message
  deriving stock (Eq, Show)

instance ToJSON SendMessageResponse where
  toJSON = \case
    ResponseTask task -> objectOf ["task" .=! task]
    ResponseMessage message -> objectOf ["message" .=! message]

instance FromJSON SendMessageResponse where
  parseJSON = withObject "SendMessageResponse" $ \o ->
    case (KM.lookup "task" o, KM.lookup "message" o) of
      (Just task, _) -> ResponseTask <$> parseJSON task
      (_, Just message) -> ResponseMessage <$> parseJSON message
      _ -> fail "a send message response holds neither task nor message"

-- | The parameters of @GetTask@.
data GetTaskRequest = GetTaskRequest
  { getTaskTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when the interface names one.
  , getTaskId :: Text
  -- ^ The task to get; required.
  , getTaskHistoryLength :: Maybe Int
  -- ^ At most that many of the last messages; all of them when absent.
  }
  deriving stock (Eq, Show)

instance ToJSON GetTaskRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? getTaskTenant request
      , "id" .=! getTaskId request
      , "historyLength" .=? getTaskHistoryLength request
      ]

instance FromJSON GetTaskRequest where
  parseJSON = withObject "GetTaskRequest" $ \o ->
    GetTaskRequest
      <$> optTextField o "tenant"
      <*> o .: "id"
      <*> o .:? "historyLength"

-- | The parameters of @CancelTask@.
data CancelTaskRequest = CancelTaskRequest
  { cancelTaskTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when the interface names one.
  , cancelTaskId :: Text
  -- ^ The task to cancel; required.
  , cancelTaskMetadata :: Maybe Object
  -- ^ Metadata of the request, kept as the JSON it was received as.
  }
  deriving stock (Eq, Show)

instance ToJSON CancelTaskRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? cancelTaskTenant request
      , "id" .=! cancelTaskId request
      , "metadata" .=? cancelTaskMetadata request
      ]

instance FromJSON CancelTaskRequest where
  parseJSON = withObject "CancelTaskRequest" $ \o ->
    CancelTaskRequest
      <$> optTextField o "tenant"
      <*> o .: "id"
      <*> o .:? "metadata"

-- | The parameters of @SubscribeToTask@.
data SubscribeToTaskRequest = SubscribeToTaskRequest
  { subscribeTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when the interface names one.
  , subscribeTaskId :: Text
  -- ^ The task to subscribe to; required.
  }
  deriving stock (Eq, Show)

instance ToJSON SubscribeToTaskRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? subscribeTenant request
      , "id" .=! subscribeTaskId request
      ]

instance FromJSON SubscribeToTaskRequest where
  parseJSON = withObject "SubscribeToTaskRequest" $ \o ->
    SubscribeToTaskRequest <$> optTextField o "tenant" <*> o .: "id"

-- | The parameters of @ListTasks@: every field narrows the listing or sizes its pages.
data ListTasksRequest = ListTasksRequest
  { listTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when the interface names one.
  , listContextId :: Maybe Text
  -- ^ Only the tasks of that conversation.
  , listStatus :: Maybe TaskState
  -- ^ Only the tasks in that state.
  , listPageSize :: Maybe Int
  -- ^ Between 1 and 100; 50 when absent.
  , listPageToken :: Maybe Text
  -- ^ The 'listNextPageToken' of the previous page.
  , listHistoryLength :: Maybe Int
  -- ^ At most that many of the last messages of each task; all of them when absent.
  , listStatusTimestampAfter :: Maybe UTCTime
  -- ^ Only the tasks whose status is at least that recent.
  , listIncludeArtifacts :: Bool
  -- ^ Without it the tasks come back without their artifacts.
  }
  deriving stock (Eq, Show)

-- | Every task, 50 per page, without the artifacts.
defaultListTasksRequest :: ListTasksRequest
defaultListTasksRequest =
  ListTasksRequest Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

instance ToJSON ListTasksRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? listTenant request
      , "contextId" .=? listContextId request
      , "status" .=? listStatus request
      , "pageSize" .=? listPageSize request
      , "pageToken" .=? listPageToken request
      , "historyLength" .=? listHistoryLength request
      , "statusTimestampAfter" .=? (formatTimestamp <$> listStatusTimestampAfter request)
      , flagField "includeArtifacts" (listIncludeArtifacts request)
      ]

instance FromJSON ListTasksRequest where
  parseJSON = withObject "ListTasksRequest" $ \o -> do
    status <- o .:? "status"
    rawStatusTimestamp <- o .:? "statusTimestampAfter"
    statusTimestamp <- traverse parseProtocolTimestamp rawStatusTimestamp
    ListTasksRequest
      <$> optTextField o "tenant"
      <*> optTextField o "contextId"
      <*> pure (if status == Just TaskStateUnspecified then Nothing else status)
      <*> o .:? "pageSize"
      <*> optTextField o "pageToken"
      <*> o .:? "historyLength"
      <*> pure statusTimestamp
      <*> boolField o "includeArtifacts"
    where
      parseProtocolTimestamp text =
        case parseTimestamp text of
          Just time -> pure time
          Nothing -> fail ("timestamp is not a protocol timestamp: " <> T.unpack text)

-- | One page of tasks, most recently updated first.
data ListTasksResponse = ListTasksResponse
  { listTasks :: [Task]
  -- ^ The tasks of the page; required, empty on a page with no task.
  , listNextPageToken :: Text
  -- ^ The token of the next page, empty on the last page; required.
  , listResponsePageSize :: Int
  -- ^ The page size the server used; required.
  , listTotalSize :: Int
  -- ^ How many tasks match, over all pages; required.
  }
  deriving stock (Eq, Show)

instance ToJSON ListTasksResponse where
  toJSON response =
    objectOf
      [ "tasks" .=! listTasks response
      , "nextPageToken" .=! listNextPageToken response
      , "pageSize" .=! listResponsePageSize response
      , "totalSize" .=! listTotalSize response
      ]

instance FromJSON ListTasksResponse where
  parseJSON = withObject "ListTasksResponse" $ \o ->
    ListTasksResponse
      <$> o .: "tasks"
      <*> o .: "nextPageToken"
      <*> o .: "pageSize"
      <*> o .: "totalSize"

-- | One way to reach an agent: an address, the binding spoken there and the protocol version.
data AgentInterface = AgentInterface
  { interfaceUrl :: Text
  -- ^ The absolute address of the interface.
  , interfaceProtocolBinding :: Text
  -- ^ @JSONRPC@, @GRPC@ or @HTTP+JSON@. This library speaks @JSONRPC@.
  , interfaceTenant :: Maybe Text
  -- ^ The tenant the interface serves, when it serves one.
  , interfaceProtocolVersion :: Text
  -- ^ Major and minor, for example @1.0@.
  }
  deriving stock (Eq, Show)

instance ToJSON AgentInterface where
  toJSON interface =
    objectOf
      [ "url" .=! interfaceUrl interface
      , "protocolBinding" .=! interfaceProtocolBinding interface
      , "tenant" .=? interfaceTenant interface
      , "protocolVersion" .=! interfaceProtocolVersion interface
      ]

instance FromJSON AgentInterface where
  parseJSON = withObject "AgentInterface" $ \o ->
    AgentInterface
      <$> textField o "url"
      <*> textField o "protocolBinding"
      <*> optTextField o "tenant"
      <*> textField o "protocolVersion"

-- | Who runs an agent.
data AgentProvider = AgentProvider
  { providerUrl :: Text
  -- ^ The address of the organization.
  , providerOrganization :: Text
  -- ^ The name of the organization.
  }
  deriving stock (Eq, Show)

instance ToJSON AgentProvider where
  toJSON provider = objectOf ["url" .=! providerUrl provider, "organization" .=! providerOrganization provider]

instance FromJSON AgentProvider where
  parseJSON = withObject "AgentProvider" $ \o -> AgentProvider <$> textField o "url" <*> textField o "organization"

-- | An extension of the protocol an agent supports.
data AgentExtension = AgentExtension
  { extensionUri :: Text
  -- ^ The URI that names the extension.
  , extensionDescription :: Maybe Text
  -- ^ An optional explanation of the extension.
  , extensionRequired :: Bool
  -- ^ The client must say it supports the extension, or its requests are refused.
  , extensionParams :: Maybe Object
  -- ^ The parameters of the extension, kept as the JSON they were received as.
  }
  deriving stock (Eq, Show)

instance ToJSON AgentExtension where
  toJSON extension =
    objectOf
      [ "uri" .=! extensionUri extension
      , "description" .=? extensionDescription extension
      , flagField "required" (extensionRequired extension)
      , "params" .=? extensionParams extension
      ]

instance FromJSON AgentExtension where
  parseJSON = withObject "AgentExtension" $ \o ->
    AgentExtension <$> textField o "uri" <*> optTextField o "description" <*> boolField o "required" <*> o .:? "params"

-- | The optional features an agent supports. A feature that is not named is not supported.
data AgentCapabilities = AgentCapabilities
  { capabilityStreaming :: Maybe Bool
  -- ^ Whether the agent supports streaming messages; absent means not supported.
  , capabilityPushNotifications :: Maybe Bool
  -- ^ Whether the agent supports push notifications; absent means not supported.
  , capabilityExtensions :: [AgentExtension]
  -- ^ The extensions the agent supports.
  , capabilityExtendedAgentCard :: Maybe Bool
  -- ^ Whether the agent supports the extended agent card; absent means not supported.
  }
  deriving stock (Eq, Show)

-- | No optional feature.
noCapabilities :: AgentCapabilities
noCapabilities = AgentCapabilities Nothing Nothing [] Nothing

instance ToJSON AgentCapabilities where
  toJSON capabilities =
    objectOf
      [ "streaming" .=? capabilityStreaming capabilities
      , "pushNotifications" .=? capabilityPushNotifications capabilities
      , "extensions" .=* capabilityExtensions capabilities
      , "extendedAgentCard" .=? capabilityExtendedAgentCard capabilities
      ]

instance FromJSON AgentCapabilities where
  parseJSON = withObject "AgentCapabilities" $ \o ->
    AgentCapabilities
      <$> o .:? "streaming"
      <*> o .:? "pushNotifications"
      <*> listField o "extensions"
      <*> o .:? "extendedAgentCard"

-- | Something an agent can do, as it tells its clients.
data AgentSkill = AgentSkill
  { skillId :: Text
  -- ^ Unique within the card.
  , skillName :: Text
  -- ^ The name of the skill.
  , skillDescription :: Text
  -- ^ What the skill does.
  , skillTags :: [Text]
  -- ^ The keywords the skill is found by.
  , skillExamples :: [Text]
  -- ^ Example prompts the skill answers.
  , skillInputModes :: [Text]
  -- ^ The media types the skill accepts.
  , skillOutputModes :: [Text]
  -- ^ The media types the skill produces.
  , skillSecurityRequirements :: [Value]
  -- ^ Not interpreted by this library.
  }
  deriving stock (Eq, Show)

instance ToJSON AgentSkill where
  toJSON skill =
    objectOf
      [ "id" .=! skillId skill
      , "name" .=! skillName skill
      , "description" .=! skillDescription skill
      , "tags" .=! skillTags skill
      , "examples" .=* skillExamples skill
      , "inputModes" .=* skillInputModes skill
      , "outputModes" .=* skillOutputModes skill
      , "securityRequirements" .=* skillSecurityRequirements skill
      ]

instance FromJSON AgentSkill where
  parseJSON = withObject "AgentSkill" $ \o ->
    AgentSkill
      <$> textField o "id"
      <*> textField o "name"
      <*> textField o "description"
      <*> listField o "tags"
      <*> listField o "examples"
      <*> listField o "inputModes"
      <*> listField o "outputModes"
      <*> listField o "securityRequirements"

-- | What an agent says about itself: who it is, where it is reached and what it can do. A server
-- gives it at @\/.well-known\/agent-card.json@.
data AgentCard = AgentCard
  { cardName :: Text
  -- ^ The name of the agent.
  , cardDescription :: Text
  -- ^ What the agent does.
  , cardSupportedInterfaces :: [AgentInterface]
  -- ^ In the order the agent prefers them.
  , cardProvider :: Maybe AgentProvider
  -- ^ Who runs the agent.
  , cardVersion :: Text
  -- ^ The version of the agent, not of the protocol.
  , cardDocumentationUrl :: Maybe Text
  -- ^ Where the documentation of the agent is.
  , cardCapabilities :: AgentCapabilities
  -- ^ The optional features the agent supports.
  , cardSecuritySchemes :: Maybe Object
  -- ^ Not interpreted by this library.
  , cardSecurityRequirements :: [Value]
  -- ^ Not interpreted by this library.
  , cardDefaultInputModes :: [Text]
  -- ^ The media types the agent accepts when a skill names none.
  , cardDefaultOutputModes :: [Text]
  -- ^ The media types the agent produces when a skill names none.
  , cardSkills :: [AgentSkill]
  -- ^ What the agent can do.
  , cardSignatures :: [Value]
  -- ^ Not verified by this library.
  , cardIconUrl :: Maybe Text
  -- ^ The address of the icon of the agent.
  }
  deriving stock (Eq, Show)

instance ToJSON AgentCard where
  toJSON card =
    objectOf
      [ "name" .=! cardName card
      , "description" .=! cardDescription card
      , "supportedInterfaces" .=! cardSupportedInterfaces card
      , "provider" .=? cardProvider card
      , "version" .=! cardVersion card
      , "documentationUrl" .=? cardDocumentationUrl card
      , "capabilities" .=! cardCapabilities card
      , "securitySchemes" .=? cardSecuritySchemes card
      , "securityRequirements" .=* cardSecurityRequirements card
      , "defaultInputModes" .=! cardDefaultInputModes card
      , "defaultOutputModes" .=! cardDefaultOutputModes card
      , "skills" .=! cardSkills card
      , "signatures" .=* cardSignatures card
      , "iconUrl" .=? cardIconUrl card
      ]

instance FromJSON AgentCard where
  parseJSON = withObject "AgentCard" $ \o ->
    AgentCard
      <$> textField o "name"
      <*> textField o "description"
      <*> listField o "supportedInterfaces"
      <*> o .:? "provider"
      <*> textField o "version"
      <*> optTextField o "documentationUrl"
      <*> o .:? "capabilities" .!= noCapabilities
      <*> o .:? "securitySchemes"
      <*> listField o "securityRequirements"
      <*> listField o "defaultInputModes"
      <*> listField o "defaultOutputModes"
      <*> listField o "skills"
      <*> listField o "signatures"
      <*> optTextField o "iconUrl"
