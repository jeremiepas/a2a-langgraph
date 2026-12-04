-- | The tests of the data model of the Agent2Agent (A2A) protocol.
module Network.A2A.TypesSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Network.A2A.Types
  ( Artifact (..)
  , Message (..)
  , Part (..)
  , PartContent (..)
  , Role (..)
  , StreamResponse (..)
  , Task (..)
  , TaskArtifactUpdateEvent (..)
  , TaskState (..)
  , TaskStatus (..)
  , TaskStatusUpdateEvent (..)
  , artifactOf
  , dataPart
  , formatTimestamp
  , isInterrupted
  , isTerminal
  , messageText
  , newId
  , newMessage
  , parseTimestamp
  , partsText
  , rawPart
  , roleName
  , taskStateFromName
  , taskStateName
  , taskText
  , textPart
  , urlPart
  )
import Test.Hspec (Spec, describe, it, shouldBe)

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

  it "classifies completed, failed, canceled and rejected as terminal and input-required and auth-required as interrupted" $ do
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

  it "decodes and encodes the four kinds of part" $ do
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

  it "round-trips bytes as base64, including URL-safe unpadded input" $ do
    decode "{\"raw\": \"-_8\"}"
      `shouldBe` Just (Part (PartRaw (ByteString.pack [0xFB, 0xFF])) Nothing Nothing Nothing)
    rawField (rawPart "application/octet-stream" (ByteString.pack [0x00, 0x01, 0x02]))
      `shouldBe` Just (String "AAEC")

  it "writes camelCase names and protocol enumeration names" $ do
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

  it "defaults absent optional fields and ignores unknown fields" $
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

  it "round-trips the task of the specification and writes a millisecond timestamp" $ do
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

  it "writes timestamps as UTC with three fractional digits and refuses an offset" $ do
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

  it "rejects a task without id and a status without state" $ do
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

  it "decodes an artifact chunk with append and lastChunk and defaults the absent flags to false" $ do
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

  it "reads a stream response as exactly one payload and prefers task over message" $ do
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
