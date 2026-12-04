-- | The data model of the Agent2Agent (A2A) protocol, version 1.0, with its JSON encoding.
--
-- The encoding follows the protocol: field names in camelCase, enumerations by their protocol
-- name (@TASK_STATE_WORKING@, @ROLE_USER@), timestamps in UTC with milliseconds, bytes in base64.
-- An absent field decodes to the default value of its type, and a field this library does not
-- know is ignored, so a newer peer is still understood.
--
-- Security schemes, security requirements, agent card signatures and push notification
-- configurations are kept as the JSON they were received as: this version does not interpret them.
module Network.A2A.Types
  ( -- * Tasks
    Task (..)
  , TaskStatus (..)
  , TaskState (..)
  , isTerminal
  , isInterrupted
  , taskStateName
  , taskText

    -- * Messages
  , Message (..)
  , Role (..)
  , Part (..)
  , PartContent (..)
  , textPart
  , dataPart
  , urlPart
  , rawPart
  , partsText
  , messageText
  , newMessage
  , newId

    -- * Artifacts
  , Artifact (..)
  , artifactOf

    -- * Stream events
  , TaskStatusUpdateEvent (..)
  , TaskArtifactUpdateEvent (..)
  , StreamResponse (..)

    -- * Requests and responses
  , SendMessageRequest (..)
  , sendRequest
  , SendMessageConfiguration (..)
  , defaultConfiguration
  , SendMessageResponse (..)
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
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Network.A2A.Internal.Json

-- | Where a task stands. The names of the protocol are given by 'taskStateName'.
data TaskState
  = -- | The state of a peer that sent none, or one this library does not know.
    TaskStateUnspecified
  | -- | The task exists and the agent has not started it.
    TaskSubmitted
  | -- | The agent is working on the task.
    TaskWorking
  | -- | The task ended successfully. Terminal.
    TaskCompleted
  | -- | The task ended because the agent failed. Terminal.
    TaskFailed
  | -- | The task ended because someone canceled it. Terminal.
    TaskCanceled
  | -- | The agent waits for another message on the same task.
    TaskInputRequired
  | -- | The agent refused the task. Terminal.
    TaskRejected
  | -- | The agent waits for the client to authenticate somewhere.
    TaskAuthRequired
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The name of a state in the protocol, for example @TASK_STATE_INPUT_REQUIRED@.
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

-- | A state that never changes again: completed, failed, canceled or rejected.
isTerminal :: TaskState -> Bool
isTerminal state = state `elem` [TaskCompleted, TaskFailed, TaskCanceled, TaskRejected]

-- | A state in which the agent waits for the client: input required or authentication required.
isInterrupted :: TaskState -> Bool
isInterrupted state = state `elem` [TaskInputRequired, TaskAuthRequired]

instance ToJSON TaskState where
  toJSON = String . taskStateName

instance FromJSON TaskState where
  parseJSON = withText "TaskState" $ \name ->
    pure (case [s | s <- [minBound .. maxBound], taskStateName s == name] of
      state : _ -> state
      [] -> TaskStateUnspecified)

-- | Who wrote a message.
data Role
  = -- | No role, or one this library does not know.
    RoleUnspecified
  | -- | The client.
    RoleUser
  | -- | The agent.
    RoleAgent
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The name of a role in the protocol, for example @ROLE_USER@.
roleName :: Role -> Text
roleName = \case
  RoleUnspecified -> "ROLE_UNSPECIFIED"
  RoleUser -> "ROLE_USER"
  RoleAgent -> "ROLE_AGENT"

instance ToJSON Role where
  toJSON = String . roleName

instance FromJSON Role where
  parseJSON = withText "Role" $ \name ->
    pure (case [r | r <- [minBound .. maxBound], roleName r == name] of
      role : _ -> role
      [] -> RoleUnspecified)

-- | What a part holds: exactly one of a text, bytes, an address, or a JSON value.
data PartContent
  = PartText Text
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
  -- ^ The text, bytes, address or JSON value the part holds.
  , partMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
  , partFilename :: Maybe Text
  -- ^ The name of the file the content comes from, when it has one.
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
  -- ^ The task the message continues. A client names only a task that exists.
  , messageRole :: Role
  -- ^ Who wrote the message.
  , messageParts :: [Part]
  -- ^ The content of the message, in the order it was written.
  , messageMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
  , messageExtensions :: [Text]
  -- ^ The extensions the message uses.
  , messageReferenceTaskIds :: [Text]
  -- ^ The tasks the message refers to.
  }
  deriving stock (Eq, Show)

-- | The texts of the parts of a message, one per line.
messageText :: Message -> Text
messageText = partsText . messageParts

-- | A new identifier: a random UUID.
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
      <$> textField o "messageId"
      <*> optTextField o "contextId"
      <*> optTextField o "taskId"
      <*> o .:? "role" .!= RoleUnspecified
      <*> listField o "parts"
      <*> o .:? "metadata"
      <*> listField o "extensions"
      <*> listField o "referenceTaskIds"

-- | The state of a task, with what the agent says about it and when it was reached.
data TaskStatus = TaskStatus
  { statusState :: TaskState
  -- ^ Where the task stands.
  , statusMessage :: Maybe Message
  -- ^ What the agent says about the state, when it says anything.
  , statusTimestamp :: Maybe UTCTime
  -- ^ When the task reached the state, in UTC.
  }
  deriving stock (Eq, Show)

instance ToJSON TaskStatus where
  toJSON status =
    objectOf
      [ "state" .=! statusState status
      , "message" .=? statusMessage status
      , "timestamp" .=? (timestampText <$> statusTimestamp status)
      ]

instance FromJSON TaskStatus where
  parseJSON = withObject "TaskStatus" $ \o ->
    TaskStatus <$> o .:? "state" .!= TaskStateUnspecified <*> o .:? "message" <*> o .:? "timestamp"

-- A timestamp of the protocol: UTC, milliseconds, the suffix Z.
timestampText :: UTCTime -> Text
timestampText time =
  T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" time <> "." <> take 3 (formatTime defaultTimeLocale "%q" time) <> "Z")

-- | Something an agent produced for a task.
data Artifact = Artifact
  { artifactId :: Text
  -- ^ Unique within its task.
  , artifactName :: Maybe Text
  -- ^ A short name a person can read.
  , artifactDescription :: Maybe Text
  -- ^ What the artifact holds.
  , artifactParts :: [Part]
  -- ^ The content of the artifact, in the order it was written.
  , artifactMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
  , artifactExtensions :: [Text]
  -- ^ The extensions the artifact uses.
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
      <$> textField o "artifactId"
      <*> optTextField o "name"
      <*> optTextField o "description"
      <*> listField o "parts"
      <*> o .:? "metadata"
      <*> listField o "extensions"

-- | A unit of work an agent does for a client.
data Task = Task
  { taskId :: Text
  -- ^ Chosen by the agent.
  , taskContextId :: Maybe Text
  -- ^ The conversation the task belongs to.
  , taskStatus :: TaskStatus
  -- ^ Where the task stands, with an optional message and timestamp.
  , taskArtifacts :: [Artifact]
  -- ^ What the agent produced, in the order it produced it.
  , taskHistory :: [Message]
  -- ^ The messages of the task, oldest first.
  , taskMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
  }
  deriving stock (Eq, Show)

-- | The texts of the artifacts of a task, one per line.
taskText :: Task -> Text
taskText = partsText . concatMap artifactParts . taskArtifacts

instance ToJSON Task where
  toJSON task =
    objectOf
      [ "id" .=! taskId task
      , "contextId" .=? taskContextId task
      , "status" .=! taskStatus task
      , "artifacts" .=* taskArtifacts task
      , "history" .=* taskHistory task
      , "metadata" .=? taskMetadata task
      ]

instance FromJSON Task where
  parseJSON = withObject "Task" $ \o ->
    Task
      <$> textField o "id"
      <*> optTextField o "contextId"
      <*> o .: "status"
      <*> listField o "artifacts"
      <*> listField o "history"
      <*> o .:? "metadata"

-- | The status of a task changed.
data TaskStatusUpdateEvent = TaskStatusUpdateEvent
  { statusUpdateTaskId :: Text
  -- ^ The task whose status changed.
  , statusUpdateContextId :: Text
  -- ^ The conversation the task belongs to.
  , statusUpdateStatus :: TaskStatus
  -- ^ The new state, with an optional message and timestamp.
  , statusUpdateMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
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
    TaskStatusUpdateEvent <$> textField o "taskId" <*> textField o "contextId" <*> o .: "status" <*> o .:? "metadata"

-- | A task got an artifact, or more of one.
data TaskArtifactUpdateEvent = TaskArtifactUpdateEvent
  { artifactUpdateTaskId :: Text
  -- ^ The task that got the artifact.
  , artifactUpdateContextId :: Text
  -- ^ The conversation the task belongs to.
  , artifactUpdateArtifact :: Artifact
  -- ^ The artifact, or the next chunk of one.
  , artifactUpdateAppend :: Bool
  -- ^ The parts are added to the artifact of the same identifier instead of replacing it.
  , artifactUpdateLastChunk :: Bool
  -- ^ Nothing more will be added to this artifact.
  , artifactUpdateMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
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
      <$> textField o "taskId"
      <*> textField o "contextId"
      <*> o .: "artifact"
      <*> boolField o "append"
      <*> boolField o "lastChunk"
      <*> o .:? "metadata"

-- | One element of a stream: the task, a direct message, or an update of the task.
data StreamResponse
  = StreamTask Task
  | StreamMessage Message
  | StreamStatusUpdate TaskStatusUpdateEvent
  | StreamArtifactUpdate TaskArtifactUpdateEvent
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
  -- ^ The tenant of the agent interface, when it has one.
  , sendMessage :: Message
  -- ^ The message to send.
  , sendConfiguration :: Maybe SendMessageConfiguration
  -- ^ How the client wants the message handled; the default when absent.
  , sendMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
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
    SendMessageRequest <$> optTextField o "tenant" <*> o .: "message" <*> o .:? "configuration" <*> o .:? "metadata"

-- | The answer to @SendMessage@: a task, or a direct message when the agent tracks no task.
data SendMessageResponse
  = ResponseTask Task
  | ResponseMessage Message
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
  -- ^ The tenant of the agent interface, when it has one.
  , getTaskId :: Text
  -- ^ The task to read.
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
    GetTaskRequest <$> optTextField o "tenant" <*> textField o "id" <*> o .:? "historyLength"

-- | The parameters of @CancelTask@.
data CancelTaskRequest = CancelTaskRequest
  { cancelTaskTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when it has one.
  , cancelTaskId :: Text
  -- ^ The task to cancel.
  , cancelTaskMetadata :: Maybe Object
  -- ^ Extra values, kept as the JSON they were received as.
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
    CancelTaskRequest <$> optTextField o "tenant" <*> textField o "id" <*> o .:? "metadata"

-- | The parameters of @SubscribeToTask@.
data SubscribeToTaskRequest = SubscribeToTaskRequest
  { subscribeTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when it has one.
  , subscribeTaskId :: Text
  -- ^ The task whose events the client wants.
  }
  deriving stock (Eq, Show)

instance ToJSON SubscribeToTaskRequest where
  toJSON request = objectOf ["tenant" .=? subscribeTenant request, "id" .=! subscribeTaskId request]

instance FromJSON SubscribeToTaskRequest where
  parseJSON = withObject "SubscribeToTaskRequest" $ \o ->
    SubscribeToTaskRequest <$> optTextField o "tenant" <*> textField o "id"

-- | The parameters of @ListTasks@: every field narrows the listing or sizes its pages.
data ListTasksRequest = ListTasksRequest
  { listTenant :: Maybe Text
  -- ^ The tenant of the agent interface, when it has one.
  , listContextId :: Maybe Text
  -- ^ Keep only the tasks of that conversation.
  , listStatus :: Maybe TaskState
  -- ^ Keep only the tasks in that state.
  , listPageSize :: Maybe Int
  -- ^ Between 1 and 100; 50 when absent.
  , listPageToken :: Maybe Text
  -- ^ The 'listNextPageToken' of the previous page.
  , listHistoryLength :: Maybe Int
  -- ^ At most that many of the last messages in each task; all of them when absent.
  , listStatusTimestampAfter :: Maybe UTCTime
  -- ^ Keep only the tasks whose status timestamp is at or after that time.
  , listIncludeArtifacts :: Bool
  -- ^ Without it the tasks come back without their artifacts.
  }
  deriving stock (Eq, Show)

-- | Every task, 50 per page, without the artifacts.
defaultListTasksRequest :: ListTasksRequest
defaultListTasksRequest = ListTasksRequest Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

instance ToJSON ListTasksRequest where
  toJSON request =
    objectOf
      [ "tenant" .=? listTenant request
      , "contextId" .=? listContextId request
      , "status" .=? listStatus request
      , "pageSize" .=? listPageSize request
      , "pageToken" .=? listPageToken request
      , "historyLength" .=? listHistoryLength request
      , "statusTimestampAfter" .=? (timestampText <$> listStatusTimestampAfter request)
      , flagField "includeArtifacts" (listIncludeArtifacts request)
      ]

instance FromJSON ListTasksRequest where
  parseJSON = withObject "ListTasksRequest" $ \o -> do
    status <- o .:? "status"
    ListTasksRequest
      <$> optTextField o "tenant"
      <*> optTextField o "contextId"
      <*> pure (if status == Just TaskStateUnspecified then Nothing else status)
      <*> o .:? "pageSize"
      <*> optTextField o "pageToken"
      <*> o .:? "historyLength"
      <*> o .:? "statusTimestampAfter"
      <*> boolField o "includeArtifacts"

-- | One page of tasks, most recently updated first.
data ListTasksResponse = ListTasksResponse
  { listTasks :: [Task]
  -- ^ The tasks of the page, most recently updated first.
  , listNextPageToken :: Text
  -- ^ Empty on the last page.
  , listResponsePageSize :: Int
  , listTotalSize :: Int
  -- ^ How many tasks match, over all pages.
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
      <$> listField o "tasks"
      <*> textField o "nextPageToken"
      <*> o .:? "pageSize" .!= 0
      <*> o .:? "totalSize" .!= 0

-- | One way to reach an agent: an address, the binding spoken there and the protocol version.
data AgentInterface = AgentInterface
  { interfaceUrl :: Text
  -- ^ Where the interface answers.
  , interfaceProtocolBinding :: Text
  -- ^ @JSONRPC@, @GRPC@ or @HTTP+JSON@. This library speaks @JSONRPC@.
  , interfaceTenant :: Maybe Text
  -- ^ The tenant a request must name, when the interface has one.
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
  -- ^ Where the provider is reached.
  , providerOrganization :: Text
  -- ^ The name of the provider.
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
  -- ^ What the extension adds.
  , extensionRequired :: Bool
  -- ^ The client must say it supports the extension, or its requests are refused.
  , extensionParams :: Maybe Object
  -- ^ Parameters of the extension, kept as JSON.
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
  -- ^ Whether the agent streams the events of a task.
  , capabilityPushNotifications :: Maybe Bool
  -- ^ Whether the agent accepts push notification configurations.
  , capabilityExtensions :: [AgentExtension]
  -- ^ The extensions the agent supports.
  , capabilityExtendedAgentCard :: Maybe Bool
  -- ^ Whether the agent serves an extended agent card.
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
  -- ^ Unique within the agent card.
  , skillName :: Text
  -- ^ A short name a person can read.
  , skillDescription :: Text
  -- ^ What the skill does.
  , skillTags :: [Text]
  -- ^ Words that describe the skill.
  , skillExamples :: [Text]
  -- ^ Things a client can ask the skill.
  , skillInputModes :: [Text]
  -- ^ The media types the skill reads.
  , skillOutputModes :: [Text]
  -- ^ The media types the skill writes.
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
  -- ^ Where a person can read about the agent.
  , cardCapabilities :: AgentCapabilities
  -- ^ The optional features the agent supports.
  , cardSecuritySchemes :: Maybe Object
  -- ^ Not interpreted by this library.
  , cardSecurityRequirements :: [Value]
  -- ^ Not interpreted by this library.
  , cardDefaultInputModes :: [Text]
  -- ^ The media types the agent reads unless an interface says otherwise.
  , cardDefaultOutputModes :: [Text]
  -- ^ The media types the agent writes unless an interface says otherwise.
  , cardSkills :: [AgentSkill]
  -- ^ What the agent can do.
  , cardSignatures :: [Value]
  -- ^ Not verified by this library.
  , cardIconUrl :: Maybe Text
  -- ^ Where the icon of the agent is.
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
