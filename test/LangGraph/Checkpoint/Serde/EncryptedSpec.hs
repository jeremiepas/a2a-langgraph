module LangGraph.Checkpoint.Serde.EncryptedSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (serdeEncode)
  , TypeTag (..)
  , defaultSerdeConfig
  , dumpsTyped
  , typedPayload
  , typedTag
  )
import LangGraph.Checkpoint.Serde.Encrypted
  ( EncryptedSerializer (..)
  , aesCipherFromEnv
  , aesCipherKey
  , aesCipherName
  , aesKeyBytes
  , encryptedDumpsTyped
  , encryptedLoadsTyped
  , mkAESKey
  , newAesCipher
  )
import LangGraph.Checkpoint.Serde.EventHooks (Serde (..))
import LangGraph.Checkpoint.Serde.JsonPlus ()
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldNotBe
  , shouldReturn
  , shouldSatisfy
  )

-- | The environment variable that holds the AES key.
aesKeyEnvVar :: String
aesKeyEnvVar = "LANGGRAPH_AES_KEY"

-- | Run an action with @LANGGRAPH_AES_KEY@ set to the given value, restoring
-- the previous environment afterwards.
withAesKeyEnv :: Maybe String -> IO a -> IO a
withAesKeyEnv value action =
  bracket (lookupEnv aesKeyEnvVar) restore $ \_ -> do
    setValue value
    action
  where
    setValue Nothing = unsetEnv aesKeyEnvVar
    setValue (Just key) = setEnv aesKeyEnvVar key
    restore = setValue

-- | The three key lengths AES accepts.
validKeys :: [ByteString]
validKeys =
  [ ByteString8.pack "1234567890123456"
  , ByteString8.pack "123456789012345678901234"
  , ByteString8.pack "12345678901234567890123456789012"
  ]

-- | An inner serializer with the default allowlist that reports no events.
defaultSerde :: Serde
defaultSerde = Serde defaultSerdeConfig (const (pure ()))

-- | Build an encrypted serializer from an explicit key.
encryptedSerializerFor :: ByteString -> Either SerdeError EncryptedSerializer
encryptedSerializerFor key = do
  aesKey <- mkAESKey key
  pure (EncryptedSerializer (newAesCipher aesKey) defaultSerde)

-- | The tests of the AES key and cipher constructors.
spec :: Spec
spec = describe "LangGraph.Checkpoint.Serde.Encrypted" $ do
  describe "mkAESKey" $ do
    it "accepts a key of 16, 24 and 32 bytes" $
      mapM_
        ( \key ->
            (aesKeyBytes <$> mkAESKey key) `shouldBe` Right key
        )
        validKeys

    it "rejects a key of another length with SerdeConfigError" $
      mapM_
        ( \key ->
            mkAESKey key `shouldSatisfy` \case
              Left (SerdeConfigError reason) ->
                all
                  (`Text.isInfixOf` reason)
                  ["16", "24", "32"]
              _ -> False
        )
        [ ByteString8.pack ""
        , ByteString8.pack "123456789012345"
        , ByteString8.pack "12345678901234567"
        , ByteString8.pack "12345678901234567890123"
        , ByteString8.pack "123456789012345678901234567890123"
        ]

  describe "newAesCipher" $ do
    it "names the cipher aes and keeps the key" $
      case mkAESKey (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right key -> do
          let cipher = newAesCipher key
          aesCipherName cipher `shouldBe` "aes"
          aesCipherKey cipher `shouldBe` key

    it "names the cipher aes for every accepted key length" $
      mapM_
        ( \key ->
            case mkAESKey key of
              Left reason -> expectationFailure ("valid key rejected: " <> show reason)
              Right aesKey -> aesCipherName (newAesCipher aesKey) `shouldBe` "aes"
        )
        validKeys

  describe "aesCipherFromEnv" $ do
    it "builds the aes cipher from the environment" $
      withAesKeyEnv (Just "1234567890123456") $ do
        result <- aesCipherFromEnv
        case result of
          Left reason -> expectationFailure ("valid key rejected: " <> show reason)
          Right cipher -> aesCipherName cipher `shouldBe` "aes"

    it "reports a 15-byte environment key as SerdeConfigError" $
      withAesKeyEnv (Just "123456789012345") $ do
        result <- aesCipherFromEnv
        result `shouldSatisfy` \case
          Left (SerdeConfigError reason) ->
            all
              (`Text.isInfixOf` reason)
              ["16", "24", "32"]
          _ -> False

    it "reports a missing environment key as SerdeConfigError" $
      withAesKeyEnv Nothing $ do
        result <- aesCipherFromEnv
        result `shouldSatisfy` \case
          Left (SerdeConfigError reason) ->
            "LANGGRAPH_AES_KEY" `Text.isInfixOf` reason
          _ -> False

    it "builds an encrypted serializer from the environment key" $
      withAesKeyEnv (Just "1234567890123456") $ do
        result <- aesCipherFromEnv
        case result of
          Left reason -> expectationFailure ("valid key rejected: " <> show reason)
          Right cipher -> do
            let serde = EncryptedSerializer cipher defaultSerde
                plaintext = "secret" :: Text.Text
            encryptedLoadsTyped serde (encryptedDumpsTyped serde plaintext)
              `shouldReturn` Right plaintext

  describe "encryptedDumpsTyped" $ do
    it "writes a value under the +aes tag with an encrypted payload" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plaintext = "secret" :: Text.Text
              written = encryptedDumpsTyped serde plaintext
          Text.isSuffixOf "+aes" (unTypeTag (typedTag written)) `shouldBe` True
          typedPayload written `shouldNotBe` serdeEncode plaintext

  describe "encryptedLoadsTyped" $ do
    it "decrypts a value written by encryptedDumpsTyped" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plaintext = "secret" :: Text.Text
          encryptedLoadsTyped serde (encryptedDumpsTyped serde plaintext)
            `shouldReturn` Right plaintext

    it "reads a plain value written by the inner serializer" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plainValue =
                Map.fromList
                  [ (Text.pack "key", Text.pack "value")
                  , (Text.pack "number", Text.pack "42")
                  ]
                  :: Map.Map Text.Text Text.Text
          encryptedLoadsTyped serde (dumpsTyped plainValue)
            `shouldReturn` Right plainValue
