-- | The tests of the data model of the Agent2Agent (A2A) protocol.
module Network.A2A.TypesSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Network.A2A.Types
  ( Message (..)
  , Part (..)
  , PartContent (..)
  , Role (..)
  , TaskState (..)
  , dataPart
  , isInterrupted
  , isTerminal
  , messageText
  , newId
  , newMessage
  , partsText
  , rawPart
  , roleName
  , taskStateFromName
  , taskStateName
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

-- | The value of the @raw@ member of the JSON encoding of a part.
rawField :: Part -> Maybe Value
rawField part = case decode (encode part) of
  Just (Object fields) -> KeyMap.lookup "raw" fields
  _ -> Nothing
