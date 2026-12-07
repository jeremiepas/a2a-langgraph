module LangChain.Core.LanguageModels.ChatModelsSpec (spec) where

import Control.Exception (finally)
import Data.Aeson (toJSON)
import qualified Data.ByteString as ByteString
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import LangChain.Core.LanguageModels.ChatModels
  ( CallOptions (..)
  , ChatModel (..)
  , GenerateRequest (..)
  , ModelInput (..)
  , OutputVersion (..)
  , StreamingSwitch (..)
  , defaultCallOptions
  , defaultChatModel
  , defaultGenerateRequest
  , modelInputMessages
  , newChatModel
  , outputVersionOf
  , simpleChatModel
  )
import LangChain.Core.LanguageModels.ModelProfile (ModelProfile (..))
import LangChain.Core.Messages
  ( Content (..)
  , Message (..)
  , aiMessage
  , humanMessage
  )
import LangChain.Core.Outputs.ChatGeneration (chatGeneration)
import LangChain.Core.Outputs.ChatResult (ChatResult (..))
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (hClose, hFlush, openBinaryTempFile, stderr)
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  , shouldSatisfy
  )

-- | The tests of the chat model record and its constructors.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.ChatModels" $ do
  it "converts a ModelText into one human message and keeps ModelMessages unchanged" $ do
    modelInputMessages (ModelText "hello")
      `shouldBe` [Human (humanMessage (TextContent "hello"))]
    modelInputMessages (ModelMessages testMessages)
      `shouldBe` testMessages

  it "builds a record with simpleChatModel and generates the expected ChatResult" $ do
    let message = AI (aiMessage (TextContent "hello"))
        model = simpleChatModel "simple" (\_ -> pure message)
    chatModelType model `shouldBe` "simple"
    isNothing (chatModelStream model) `shouldBe` True
    chatModelDisableStreaming model `shouldBe` StreamingAllowed
    chatModelOutputVersion model `shouldBe` Nothing
    result <- chatModelGenerate model defaultGenerateRequest
    result
      `shouldBe` ChatResult
        { chatResultGenerations = [chatGeneration message Nothing]
        , chatResultOutput = Nothing
        }

  it "defaults the call and generation requests to empty values" $ do
    defaultCallOptions `shouldBe` CallOptions [] Map.empty
    defaultGenerateRequest `shouldBe` GenerateRequest [] [] Map.empty

  it "reads LC_OUTPUT_VERSION v1 on a fresh model" $
    withEnvironment "LC_OUTPUT_VERSION" (Just "v1") $ do
      model <- newChatModel (defaultChatModel "test" emptyGeneration)
      chatModelOutputVersion model `shouldBe` Just ContentStandardVersion
      outputVersionOf model `shouldBe` ContentStandardVersion

  it "defaults to the provider version when LC_OUTPUT_VERSION is unset" $
    withEnvironment "LC_OUTPUT_VERSION" Nothing $ do
      model <- newChatModel (defaultChatModel "test" emptyGeneration)
      chatModelOutputVersion model `shouldBe` Just ContentProviderVersion
      outputVersionOf model `shouldBe` ContentProviderVersion

  it "keeps an explicit output version over the environment" $
    withEnvironment "LC_OUTPUT_VERSION" (Just "v1") $ do
      model <-
        newChatModel
          ( (defaultChatModel "test" emptyGeneration)
              { chatModelOutputVersion = Just ContentProviderVersion
              }
          )
      chatModelOutputVersion model `shouldBe` Just ContentProviderVersion

  it "emits one profile warning naming another then future_field" $ do
    let model =
          (defaultChatModel "test" emptyGeneration)
            { chatModelProfile = Just extraProfile
            }
    (_, warning) <- captureStderr (newChatModel model)
    warning `shouldSatisfy` Text.isInfixOf "another"
    warning `shouldSatisfy` Text.isInfixOf "future_field"
    warning
      `shouldSatisfy` Text.isInfixOf "Consider upgrading langchain-core"

  it "emits no warning for a profile with only declared keys" $ do
    let model =
          (defaultChatModel "test" emptyGeneration)
            { chatModelProfile = Just declaredProfile
            }
    (_, warning) <- captureStderr (newChatModel model)
    warning `shouldBe` ""

-- | The messages used by the unchanged-list example.
testMessages :: [Message]
testMessages =
  [ Human (humanMessage (TextContent "hello"))
  , AI (aiMessage (TextContent "hi"))
  ]

-- | A generation operation that produces no candidate.
emptyGeneration :: GenerateRequest -> IO ChatResult
emptyGeneration _ = pure (ChatResult [] Nothing)

-- | A profile with only declared keys.
declaredProfile :: ModelProfile
declaredProfile =
  ModelProfile (Map.fromList [("max_input_tokens", toJSON (100 :: Int))])

-- | A profile with two undeclared keys.
extraProfile :: ModelProfile
extraProfile =
  ModelProfile
    ( Map.fromList
        [ ("max_input_tokens", toJSON (100 :: Int))
        , ("future_field", toJSON True)
        , ("another", toJSON True)
        ]
    )

-- | Run an action with an environment variable set or removed, restoring the
-- previous value afterwards.
withEnvironment :: String -> Maybe String -> IO a -> IO a
withEnvironment name value action = do
  previous <- lookupEnv name
  setOrUnset value
  action `finally` setOrUnset previous
  where
    setOrUnset Nothing = unsetEnv name
    setOrUnset (Just configured) = setEnv name configured

-- | Run an action with standard error redirected to a temporary file, and
-- answer the action result together with the captured text.
captureStderr :: IO a -> IO (a, Text)
captureStderr action = do
  temporaryDirectory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporaryDirectory "chatmodels-warning"
  previous <- hDuplicate stderr
  hDuplicateTo handle stderr
  result <- action `finally` do
    hFlush stderr
    hDuplicateTo previous stderr
    hClose previous
    hClose handle
  bytes <- ByteString.readFile path
  removeFile path
  pure (result, TextEncoding.decodeUtf8 bytes)
