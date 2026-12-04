-- | The tests of the data model of the Agent2Agent (A2A) protocol.
module Network.A2A.TypesSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Network.A2A.Types
  ( AgentCapabilities (..)
  , AgentCard (..)
  , AgentInterface (..)
  , AgentProvider (..)
  , AgentSkill (..)
  , Artifact (..)
  , CancelTaskRequest (..)
  , GetTaskRequest (..)
  , ListTasksRequest (..)
  , ListTasksResponse (..)
  , Message (..)
  , Part (..)
  , PartContent (..)
  , Role (..)
  , SendMessageConfiguration (..)
  , SendMessageRequest (..)
  , SendMessageResponse (..)
  , StreamResponse (..)
  , SubscribeToTaskRequest (..)
  , Task (..)
  , TaskArtifactUpdateEvent (..)
  , TaskState (..)
  , TaskStatus (..)
  , TaskStatusUpdateEvent (..)
  , artifactOf
  , dataPart
  , defaultConfiguration
  , defaultListTasksRequest
  , formatTimestamp
  , isInterrupted
  , isTerminal
  , messageText
  , newId
  , newMessage
  , noCapabilities
  , parseTimestamp
  , partsText
  , rawPart
  , roleName
  , sendRequest
  , taskStateFromName
  , taskStateName
  , taskText
  , textPart
  , trimTask
  , urlPart
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | The tests of the task state and role enumerations.
spec :: Spec
spec = describe "Network.A2A.Types" $ do
  it "names the nine task states and reads each name back" $ do
    let states =
          [ TaskStateUnspecified
          , TaskSubmitted
          , TaskWorking
          , TaskCompleted
          , TaskFailed
          , TaskCanceled
          , TaskInputRequired
          , TaskRejected
          , TaskAuthRequired
          ]
        names :: [Text]
        names =
          [ "TASK_STATE_UNSPECIFIED"
          , "TASK_STATE_SUBMITTED"
          , "TASK_STATE_WORKING"
          , "TASK_STATE_COMPLETED"
          , "TASK_STATE_FAILED"
          , "TASK_STATE_CANCELED"
          , "TASK_STATE_INPUT_REQUIRED"
          , "TASK_STATE_REJECTED"
          , "TASK_STATE_AUTH_REQUIRED"
          ]
    map taskStateName states `shouldBe` names
    map taskStateFromName names `shouldBe` map Just states

  it "refuses an unknown task state name" $
    taskStateFromName "TASK_STATE_DONE" `shouldBe` Nothing

  it "names the three roles" $
    map roleName [RoleUnspecified, RoleUser, RoleAgent]
      `shouldBe` ["ROLE_UNSPECIFIED", "ROLE_USER", "ROLE_AGENT"]

  it "States are terminal or interrupted: classifies completed, failed, canceled and rejected as terminal and input-required and auth-required as interrupted" $ do
    map isTerminal [TaskCompleted, TaskFailed, TaskCanceled, TaskRejected]
      `shouldBe` [True, True, True, True]
    map isInterrupted [TaskInputRequired, TaskAuthRequired]
      `shouldBe` [True, True]
    map (\state -> (isTerminal state, isInterrupted state)) [TaskStateUnspecified, TaskSubmitted, TaskWorking]
      `shouldBe` [(False, False), (False, False), (False, False)]
    map isInterrupted [TaskCompleted, TaskFailed, TaskCanceled, TaskRejected]
      `shouldBe` [False, False, False, False]
    map isTerminal [TaskInputRequired, TaskAuthRequired]
      `shouldBe` [False, False]

  it "The four kinds of part: decodes and encodes the four kinds of part" $ do
    decode "{\"text\": \"Analyze this image\", \"mediaType\": \"text/plain\"}"
      `shouldBe` Just (Part (PartText "Analyze this image") Nothing Nothing (Just "text/plain"))
    let raw =
          Part
            (PartRaw (ByteString.pack [0x00, 0x01, 0x02]))
            Nothing
            (Just "input_image.png")
            (Just "image/png")
    decode "{\"raw\": \"AAEC\", \"filename\": \"input_image.png\", \"mediaType\": \"image/png\"}"
      `shouldBe` Just raw
    decode (encode raw) `shouldBe` Just raw
    rawField raw `shouldBe` Just (String "AAEC")
    decode "{\"url\": \"https://example.com/report.pdf\"}"
      `shouldBe` Just (urlPart "https://example.com/report.pdf")
    let coordinates = object ["latitude" .= (37.7749 :: Double), "longitude" .= (-122.4194 :: Double)]
    decode "{\"data\": {\"latitude\": 37.7749, \"longitude\": -122.4194}}"
      `shouldBe` Just (Part (PartData coordinates) Nothing Nothing Nothing)
    partMediaType (dataPart coordinates) `shouldBe` Just "application/json"
    partsText [textPart "first", urlPart "second", textPart "third"] `shouldBe` "first\nthird"

  it "Bytes are base64: round-trips bytes as base64, including URL-safe unpadded input" $ do
    decode "{\"raw\": \"-_8\"}"
      `shouldBe` Just (Part (PartRaw (ByteString.pack [0xFB, 0xFF])) Nothing Nothing Nothing)
    rawField (rawPart "application/octet-stream" (ByteString.pack [0x00, 0x01, 0x02]))
      `shouldBe` Just (String "AAEC")

  it "camelCase names and protocol enumeration names: writes camelCase names and protocol enumeration names" $ do
    let message =
          Message
            { messageId = "m1"
            , messageContextId = Nothing
            , messageTaskId = Nothing
            , messageRole = RoleUser
            , messageParts = [textPart "hi"]
            , messageMetadata = Nothing
            , messageExtensions = []
            , messageReferenceTaskIds = ["t2"]
            }
        fields = case decode (encode message) of
          Just (Object value) -> value
          _ -> KeyMap.empty
    KeyMap.lookup "messageId" fields `shouldBe` Just (String "m1")
    KeyMap.lookup "role" fields `shouldBe` Just (String "ROLE_USER")
    KeyMap.lookup "referenceTaskIds" fields `shouldBe` Just (toJSON (["t2"] :: [Text]))
    KeyMap.member "message_id" fields `shouldBe` False

  it "An absent optional field is the default and an unknown field is ignored: defaults absent optional fields and ignores unknown fields" $
    decode "{\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}], \"unknownField\": 7}"
      `shouldBe` Just (Message "m1" Nothing Nothing RoleUser [textPart "hi"] Nothing [] [])

  it "creates a message with a fresh identifier and reads the text of its parts" $ do
    firstId <- newId
    secondId <- newId
    (firstId == secondId) `shouldBe` False
    (firstId == "") `shouldBe` False
    first <- newMessage RoleUser [textPart "Hello", dataPart (object [])]
    second <- newMessage RoleAgent [textPart "Hi"]
    (messageId first == messageId second) `shouldBe` False
    messageContextId first `shouldBe` Nothing
    messageTaskId first `shouldBe` Nothing
    messageMetadata first `shouldBe` Nothing
    messageExtensions first `shouldBe` []
    messageReferenceTaskIds first `shouldBe` []
    messageText first `shouldBe` "Hello"

  it "A task of the specification round-trips through JSON: round-trips the task of the specification and writes a millisecond timestamp" $ do
    let time = UTCTime (fromGregorian 2024 3 15) (secondsToDiffTime (10 * 3600 + 15 * 60))
        task =
          Task
            { taskId = "3f36680c-7f37-4a5f-945e-d78981fafd36"
            , taskContextId = Just "c295ea44-7534-4f78-b524-7a38915ad6e4"
            , taskStatus = TaskStatus TaskCompleted Nothing (Just time)
            , taskArtifacts = Nothing
            , taskHistory = Nothing
            , taskMetadata = Nothing
            }
    decode "{\"id\": \"3f36680c-7f37-4a5f-945e-d78981fafd36\", \"contextId\": \"c295ea44-7534-4f78-b524-7a38915ad6e4\", \"status\": {\"state\": \"TASK_STATE_COMPLETED\", \"timestamp\": \"2024-03-15T10:15:00Z\"}}"
      `shouldBe` Just task
    decode (encode task)
      `shouldBe` Just
        ( object
            [ "id" .= ("3f36680c-7f37-4a5f-945e-d78981fafd36" :: Text)
            , "contextId" .= ("c295ea44-7534-4f78-b524-7a38915ad6e4" :: Text)
            , "status"
                .= object
                  [ "state" .= ("TASK_STATE_COMPLETED" :: Text)
                  , "timestamp" .= ("2024-03-15T10:15:00.000Z" :: Text)
                  ]
            ]
        )

  it "Timestamps are UTC with three fractional digits: writes timestamps as UTC with three fractional digits and refuses an offset" $ do
    let whole = "2024-03-15T10:15:00Z"
        half = "2024-03-15T10:15:00.5Z"
        offset = "2024-03-15T11:15:00+01:00"
    fmap formatTimestamp (parseTimestamp whole)
      `shouldBe` Just "2024-03-15T10:15:00.000Z"
    fmap formatTimestamp (parseTimestamp half)
      `shouldBe` Just "2024-03-15T10:15:00.500Z"
    (parseTimestamp offset :: Maybe UTCTime) `shouldBe` Nothing

  it "writes Just [] as an empty array and Nothing as no key" $ do
    let status = TaskStatus TaskWorking Nothing Nothing
        withoutLists = Task "t1" Nothing status Nothing Nothing Nothing
        withEmptyLists = withoutLists {taskArtifacts = Just [], taskHistory = Just []}
    KeyMap.lookup "artifacts" (taskFields withoutLists) `shouldBe` Nothing
    KeyMap.lookup "history" (taskFields withoutLists) `shouldBe` Nothing
    KeyMap.lookup "artifacts" (taskFields withEmptyLists) `shouldBe` Just (Array mempty)
    KeyMap.lookup "history" (taskFields withEmptyLists) `shouldBe` Just (Array mempty)
    decode "{\"id\": \"t2\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}, \"artifacts\": [], \"history\": []}"
      `shouldBe` Just (Task "t2" Nothing status (Just []) (Just []) Nothing)

  it "trims one artifact and four messages at 0, 2 and absent" $ do
    let artifact = artifactOf "a1" [textPart "one"]
        messages =
          [ Message
              ("m" <> suffix)
              Nothing
              Nothing
              RoleUser
              [textPart ("message " <> suffix)]
              Nothing
              []
              []
          | suffix <- ["1", "2", "3", "4"]
          ]
        task =
          Task
            "t1"
            (Just "c1")
            (TaskStatus TaskCompleted Nothing Nothing)
            (Just [artifact])
            (Just messages)
            Nothing
        trimmedAt0 = trimTask (Just 0) False task
        trimmedAt2 = trimTask (Just 2) False task
        trimmedAbsent = trimTask Nothing False task
        keepsArtifacts = trimTask (Just 2) True task
    taskArtifacts trimmedAt0 `shouldBe` Nothing
    taskHistory trimmedAt0 `shouldBe` Nothing
    KeyMap.member "artifacts" (taskFields trimmedAt0) `shouldBe` False
    KeyMap.member "history" (taskFields trimmedAt0) `shouldBe` False
    taskArtifacts trimmedAt2 `shouldBe` Nothing
    taskHistory trimmedAt2 `shouldBe` Just (drop 2 messages)
    taskArtifacts trimmedAbsent `shouldBe` Nothing
    taskHistory trimmedAbsent `shouldBe` Just messages
    taskArtifacts keepsArtifacts `shouldBe` Just [artifact]
    taskHistory keepsArtifacts `shouldBe` Just (drop 2 messages)

  it "A required field that is absent fails: rejects a task without id and a status without state" $ do
    (decode "{\"status\": {\"state\": \"TASK_STATE_WORKING\"}}" :: Maybe Task)
      `shouldBe` Nothing
    (decode "{\"id\": \"t1\", \"contextId\": \"c1\"}" :: Maybe Task)
      `shouldBe` Nothing
    (decode "{}" :: Maybe TaskStatus) `shouldBe` Nothing
    (decode "{\"state\": \"TASK_STATE_WORKING\"}" :: Maybe TaskStatus)
      `shouldBe` Just (TaskStatus TaskWorking Nothing Nothing)

  it "builds an artifact and reads the text of the artifacts of a task" $ do
    let artifact = artifactOf "a1" [textPart "one", textPart "two"]
        task =
          Task
            "t1"
            Nothing
            (TaskStatus TaskCompleted Nothing Nothing)
            (Just [artifact])
            (Just [])
            Nothing
    artifactId artifact `shouldBe` "a1"
    artifactName artifact `shouldBe` Nothing
    taskText task `shouldBe` "one\ntwo"

  it "An artifact chunk with append and lastChunk: decodes an artifact chunk with append and lastChunk and defaults the absent flags to false" $ do
    let artifact = artifactOf "a1" [textPart "part one "]
        chunk = TaskArtifactUpdateEvent "t1" "c1" artifact True False Nothing
        withoutFlags = chunk {artifactUpdateAppend = False}
        chunkDocument =
          "{\"taskId\": \"t1\", \"contextId\": \"c1\", \"artifact\": {\"artifactId\": \"a1\", \"parts\": [{\"text\": \"part one \"}]}, \"append\": true, \"lastChunk\": false}"
        flagsAbsentDocument =
          "{\"taskId\": \"t1\", \"contextId\": \"c1\", \"artifact\": {\"artifactId\": \"a1\", \"parts\": [{\"text\": \"part one \"}]}}"
    decode chunkDocument `shouldBe` Just chunk
    decode flagsAbsentDocument `shouldBe` Just withoutFlags
    artifactUpdateTaskId chunk `shouldBe` "t1"
    artifactUpdateContextId chunk `shouldBe` "c1"
    artifactId (artifactUpdateArtifact chunk) `shouldBe` "a1"
    artifactParts (artifactUpdateArtifact chunk) `shouldBe` [textPart "part one "]
    artifactUpdateAppend chunk `shouldBe` True
    artifactUpdateLastChunk chunk `shouldBe` False
    artifactUpdateAppend withoutFlags `shouldBe` False
    artifactUpdateLastChunk withoutFlags `shouldBe` False
    decode (encode chunk) `shouldBe` Just chunk
    let fields = valueFields (toJSON chunk)
    KeyMap.lookup "append" fields `shouldBe` Just (Bool True)
    KeyMap.lookup "lastChunk" fields `shouldBe` Nothing

  it "A stream response holds one payload: reads a stream response as exactly one payload and prefers task over message" $ do
    let status = TaskStatus TaskWorking Nothing Nothing
        update = TaskStatusUpdateEvent "t1" "c1" status Nothing
        task = Task "t1" Nothing status Nothing Nothing Nothing
        message = Message "m1" Nothing Nothing RoleUser [textPart "hi"] Nothing [] []
        artifactUpdate = TaskArtifactUpdateEvent "t1" "c1" (artifactOf "a1" [textPart "part"]) False False Nothing
        statusDocument =
          "{\"statusUpdate\": {\"taskId\": \"t1\", \"contextId\": \"c1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}}"
        taskDocument = "{\"task\": {\"id\": \"t1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}}"
        messageDocument =
          "{\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}"
        artifactDocument =
          "{\"artifactUpdate\": {\"taskId\": \"t1\", \"contextId\": \"c1\", \"artifact\": {\"artifactId\": \"a1\", \"parts\": [{\"text\": \"part\"}]}}}"
        bothDocument =
          "{\"task\": {\"id\": \"t1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}, \"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}"
        responses =
          [ (StreamTask task, "task", taskDocument)
          , (StreamMessage message, "message", messageDocument)
          , (StreamStatusUpdate update, "statusUpdate", statusDocument)
          , (StreamArtifactUpdate artifactUpdate, "artifactUpdate", artifactDocument)
          ]
    mapM_ (\(response, _, document) -> decode document `shouldBe` Just response) responses
    mapM_ (\(response, member, _) -> KeyMap.member member (valueFields (toJSON response)) `shouldBe` True) responses
    mapM_ (\(response, _, _) -> decode (encode response) `shouldBe` Just response) responses
    decode bothDocument `shouldBe` Just (StreamTask task)

  it "rejects a stream response with no payload" $ do
    (decode "{}" :: Maybe StreamResponse) `shouldBe` Nothing
    (decode "{\"unknownField\": 7}" :: Maybe StreamResponse) `shouldBe` Nothing

  it "A send without a configuration: decodes a send request with and without a configuration" $ do
    let message = Message "m1" Nothing Nothing RoleUser [textPart "Hello"] Nothing [] []
        withoutConfiguration = SendMessageRequest Nothing message Nothing Nothing
        withConfiguration =
          SendMessageRequest
            Nothing
            message
            (Just (SendMessageConfiguration ["text/plain"] Nothing (Just 0) True))
            Nothing
        withoutConfigurationDocument =
          "{\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"Hello\"}]}}"
        withConfigurationDocument =
          "{\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"Hello\"}]}, \"configuration\": {\"acceptedOutputModes\": [\"text/plain\"], \"historyLength\": 0, \"returnImmediately\": true}}"
    decode withoutConfigurationDocument `shouldBe` Just withoutConfiguration
    decode withConfigurationDocument `shouldBe` Just withConfiguration
    decode (encode withoutConfiguration) `shouldBe` Just withoutConfiguration
    sendRequest message `shouldBe` withoutConfiguration
    sendTenant withoutConfiguration `shouldBe` Nothing
    sendConfiguration withoutConfiguration `shouldBe` Nothing
    sendMetadata withoutConfiguration `shouldBe` Nothing
    let configuration = case sendConfiguration withConfiguration of
          Just found -> found
          Nothing -> defaultConfiguration
    configurationAcceptedOutputModes configuration `shouldBe` ["text/plain"]
    configurationPushNotification configuration `shouldBe` Nothing
    configurationHistoryLength configuration `shouldBe` Just 0
    configurationReturnImmediately configuration `shouldBe` True
    (decode "{}" :: Maybe SendMessageConfiguration) `shouldBe` Just defaultConfiguration

  it "A send answer holds exactly one payload: rejects a send answer that is empty" $ do
    let status = TaskStatus TaskWorking Nothing Nothing
        task = Task "t1" Nothing status Nothing Nothing Nothing
        message = Message "m1" Nothing Nothing RoleUser [textPart "hi"] Nothing [] []
        taskDocument = "{\"task\": {\"id\": \"t1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}}"
        messageDocument = "{\"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}"
        bothDocument =
          "{\"task\": {\"id\": \"t1\", \"status\": {\"state\": \"TASK_STATE_WORKING\"}}, \"message\": {\"messageId\": \"m1\", \"role\": \"ROLE_USER\", \"parts\": [{\"text\": \"hi\"}]}}"
    (decode "{}" :: Maybe SendMessageResponse) `shouldBe` Nothing
    decode taskDocument `shouldBe` Just (ResponseTask task)
    decode messageDocument `shouldBe` Just (ResponseMessage message)
    decode bothDocument `shouldBe` Just (ResponseTask task)
    decode (encode (ResponseTask task)) `shouldBe` Just (ResponseTask task)
    decode (encode (ResponseMessage message)) `shouldBe` Just (ResponseMessage message)

  it "A list answer always carries its four fields: requires the four fields of a list answer" $ do
    let answer = ListTasksResponse [] "" 10 0
        document = "{\"tasks\": [], \"nextPageToken\": \"\", \"pageSize\": 10, \"totalSize\": 0}"
    decode document `shouldBe` Just answer
    decode (encode answer)
      `shouldBe` Just
        ( object
            [ "tasks" .= ([] :: [Task])
            , "nextPageToken" .= ("" :: Text)
            , "pageSize" .= (10 :: Int)
            , "totalSize" .= (0 :: Int)
            ]
        )
    listTasks answer `shouldBe` []
    listNextPageToken answer `shouldBe` ""
    listResponsePageSize answer `shouldBe` 10
    listTotalSize answer `shouldBe` 0
    mapM_
      (\missing -> (decode missing :: Maybe ListTasksResponse) `shouldBe` Nothing)
      [ "{\"nextPageToken\": \"\", \"pageSize\": 10, \"totalSize\": 0}"
      , "{\"tasks\": [], \"pageSize\": 10, \"totalSize\": 0}"
      , "{\"tasks\": [], \"nextPageToken\": \"\", \"totalSize\": 0}"
      , "{\"tasks\": [], \"nextPageToken\": \"\", \"pageSize\": 10}"
      ]

  it "A list request takes its defaults: defaults a list request to no filter, no page and includeArtifacts false" $ do
    let request = defaultListTasksRequest
    decode "{}" `shouldBe` Just request
    decode (encode request) `shouldBe` Just request
    listTenant request `shouldBe` Nothing
    listContextId request `shouldBe` Nothing
    listStatus request `shouldBe` Nothing
    listPageSize request `shouldBe` Nothing
    listPageToken request `shouldBe` Nothing
    listHistoryLength request `shouldBe` Nothing
    listStatusTimestampAfter request `shouldBe` Nothing
    listIncludeArtifacts request `shouldBe` False
    let filled =
          ListTasksRequest
            (Just "acme")
            (Just "c1")
            (Just TaskWorking)
            (Just 10)
            (Just "next")
            (Just 2)
            (parseTimestamp "2024-03-15T10:15:00Z")
            True
    decode (encode filled) `shouldBe` Just filled

  it "round-trips the get, cancel and subscribe requests" $ do
    let message = Message "m1" Nothing Nothing RoleUser [textPart "hi"] Nothing [] []
        metadata = case object ["trace" .= ("abc" :: Text)] of
          Object fields -> fields
          _ -> KeyMap.empty
    decode "{\"id\": \"t1\"}"
      `shouldBe` Just (GetTaskRequest Nothing "t1" Nothing)
    decode (encode (GetTaskRequest (Just "acme") "t1" (Just 3)))
      `shouldBe` Just (GetTaskRequest (Just "acme") "t1" (Just 3))
    decode (encode (CancelTaskRequest Nothing "t1" (Just metadata)))
      `shouldBe` Just (CancelTaskRequest Nothing "t1" (Just metadata))
    decode (encode (SubscribeToTaskRequest (Just "acme") "t1"))
      `shouldBe` Just (SubscribeToTaskRequest (Just "acme") "t1")
    (decode "{\"historyLength\": 3}" :: Maybe GetTaskRequest) `shouldBe` Nothing
    sendMessage (sendRequest message) `shouldBe` message

  it "The sample card of the specification decodes: decodes the sample agent card of section 8.5" $ do
    let document =
          "{\"name\": \"GeoSpatial Route Planner Agent\", \"description\": \"Provides advanced route planning, traffic analysis, and custom map generation services.\", \"supportedInterfaces\": [{\"url\": \"https://georoute-agent.example.com/a2a/v1\", \"protocolBinding\": \"JSONRPC\", \"protocolVersion\": \"1.0\"}, {\"url\": \"https://georoute-agent.example.com/a2a/grpc\", \"protocolBinding\": \"GRPC\", \"protocolVersion\": \"1.0\"}, {\"url\": \"https://georoute-agent.example.com/a2a/json\", \"protocolBinding\": \"HTTP+JSON\", \"protocolVersion\": \"1.0\"}], \"provider\": {\"organization\": \"Example Geo Services Inc.\", \"url\": \"https://www.examplegeoservices.com\"}, \"version\": \"1.2.0\", \"documentationUrl\": \"https://docs.examplegeoservices.com/georoute-agent/how-it-works\", \"capabilities\": {\"streaming\": true, \"pushNotifications\": true, \"extendedAgentCard\": true}, \"securitySchemes\": {\"google\": {\"openIdConnectSecurityScheme\": {\"openIdConnectUrl\": \"https://accounts.google.com/.well-known/openid-configuration\"}}}, \"securityRequirements\": [{\"google\": [\"openid\", \"profile\", \"email\"]}], \"defaultInputModes\": [\"application/json\", \"text/plain\"], \"defaultOutputModes\": [\"application/json\", \"image/png\"], \"skills\": [{\"id\": \"route-optimizer-traffic\", \"name\": \"Traffic-Aware Route Optimizer\", \"description\": \"Calculates the optimal driving route.\", \"tags\": [\"maps\", \"routing\"], \"examples\": [\"Plan a route from here to there.\"], \"inputModes\": [\"application/json\", \"text/plain\"], \"outputModes\": [\"application/json\"]}, {\"id\": \"custom-map-generator\", \"name\": \"Custom Map Generator\", \"description\": \"Generates custom maps.\", \"tags\": [\"maps\", \"visualization\"], \"examples\": [\"Create a custom map.\"], \"inputModes\": [\"application/json\"], \"outputModes\": [\"image/png\"]}], \"signatures\": [{\"protected\": \"eyJhbGciOiJFUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6ImtleS0xIn0\", \"signature\": \"c2lnbmF0dXJl\"}], \"iconUrl\": \"https://georoute-agent.example.com/icon.png\"}"
    case decode document of
      Nothing -> expectationFailure "the sample agent card did not decode"
      Just card -> do
        cardName card `shouldBe` "GeoSpatial Route Planner Agent"
        let interfaces = cardSupportedInterfaces card
        length interfaces `shouldBe` 3
        map interfaceProtocolBinding interfaces `shouldBe` ["JSONRPC", "GRPC", "HTTP+JSON"]
        case interfaces of
          first : _ -> do
            interfaceUrl first `shouldBe` "https://georoute-agent.example.com/a2a/v1"
            interfaceProtocolBinding first `shouldBe` "JSONRPC"
            interfaceProtocolVersion first `shouldBe` "1.0"
          [] -> expectationFailure "the card names no interface"
        let capabilities = cardCapabilities card
        capabilityStreaming capabilities `shouldBe` Just True
        capabilityPushNotifications capabilities `shouldBe` Just True
        capabilityExtendedAgentCard capabilities `shouldBe` Just True
        length (cardSkills card) `shouldBe` 2
        map skillId (cardSkills card)
          `shouldBe` ["route-optimizer-traffic", "custom-map-generator"]
        fmap providerOrganization (cardProvider card)
          `shouldBe` Just "Example Geo Services Inc."
        maybe False (KeyMap.member "google") (cardSecuritySchemes card) `shouldBe` True
        length (cardSignatures card) `shouldBe` 1

  it "A card without capabilities declares nothing: reads a card without capabilities as declaring nothing" $ do
    let document =
          "{\"name\": \"Minimal Agent\", \"description\": \"Does nothing\", \"supportedInterfaces\": [], \"version\": \"1.0\", \"defaultInputModes\": [], \"defaultOutputModes\": [], \"skills\": []}"
    case decode document of
      Nothing -> expectationFailure "the minimal agent card did not decode"
      Just card -> do
        let capabilities = cardCapabilities card
        capabilities `shouldBe` noCapabilities
        capabilityStreaming capabilities `shouldBe` Nothing
        capabilityPushNotifications capabilities `shouldBe` Nothing
        capabilityExtendedAgentCard capabilities `shouldBe` Nothing
        capabilityExtensions capabilities `shouldBe` []

  it "An interface keeps its tenant and its version: keeps an interface tenant and version and omits an absent tenant" $ do
    let document =
          "{\"url\": \"https://acme.example.com/a2a\", \"protocolBinding\": \"JSONRPC\", \"tenant\": \"acme\", \"protocolVersion\": \"1.0\"}"
        interface =
          AgentInterface
            { interfaceUrl = "https://acme.example.com/a2a"
            , interfaceProtocolBinding = "JSONRPC"
            , interfaceTenant = Just "acme"
            , interfaceProtocolVersion = "1.0"
            }
        fields = valueFields (toJSON interface)
    decode document `shouldBe` Just interface
    interfaceTenant interface `shouldBe` Just "acme"
    interfaceProtocolVersion interface `shouldBe` "1.0"
    KeyMap.lookup "tenant" fields `shouldBe` Just (String "acme")
    KeyMap.lookup "protocolVersion" fields `shouldBe` Just (String "1.0")
    let withoutTenant = interface {interfaceTenant = Nothing}
    KeyMap.member "tenant" (valueFields (toJSON withoutTenant)) `shouldBe` False
    decode (encode withoutTenant) `shouldBe` Just withoutTenant

  it "Encoding a card writes the required arrays: writes the required arrays of a card" $ do
    let card =
          AgentCard
            { cardName = "Recipe Agent"
            , cardDescription = "Cooks recipes"
            , cardSupportedInterfaces = []
            , cardProvider = Nothing
            , cardVersion = "1.0"
            , cardDocumentationUrl = Nothing
            , cardCapabilities = noCapabilities
            , cardSecuritySchemes = Nothing
            , cardSecurityRequirements = []
            , cardDefaultInputModes = []
            , cardDefaultOutputModes = []
            , cardSkills = []
            , cardSignatures = []
            , cardIconUrl = Nothing
            }
        fields = valueFields (toJSON card)
    KeyMap.lookup "provider" fields `shouldBe` Nothing
    KeyMap.lookup "defaultInputModes" fields `shouldBe` Just (Array mempty)
    KeyMap.lookup "defaultOutputModes" fields `shouldBe` Just (Array mempty)
    KeyMap.lookup "supportedInterfaces" fields `shouldBe` Just (Array mempty)
    KeyMap.lookup "capabilities" fields `shouldBe` Just (Object mempty)
    decode (encode card) `shouldBe` Just card

-- | The JSON object a task encodes to.
taskFields :: Task -> KeyMap.KeyMap Value
taskFields task = case decode (encode task) of
  Just value -> valueFields value
  Nothing -> KeyMap.empty

-- | The JSON object a value encodes to, when it encodes to an object.
valueFields :: Value -> KeyMap.KeyMap Value
valueFields (Object fields) = fields
valueFields _ = KeyMap.empty

-- | The value of the @raw@ member of the JSON encoding of a part.
rawField :: Part -> Maybe Value
rawField part = case decode (encode part) of
  Just (Object fields) -> KeyMap.lookup "raw" fields
  _ -> Nothing
