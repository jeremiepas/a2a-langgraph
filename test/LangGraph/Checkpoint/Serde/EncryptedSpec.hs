module LangGraph.Checkpoint.Serde.EncryptedSpec (spec) where

import Control.Exception (bracket)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteString8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (..)
  , TypeTag (..)
  , TypedValue (..)
  , decodeFields
  , defaultSerdeConfig
  , dumpsTyped
  , encodeField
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
  , encryptedWithAllowlist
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

-- | A caller-declared type with a stable tag, used by the allowlist scenario.
data Point = Point Int Int
  deriving stock (Eq, Show)

-- | The stable tag of 'Point'.
pointTag :: TypeTag
pointTag = TypeTag "my.app.Point"

-- | The serializer declaration of 'Point', with an explicit encoder and
-- decoder.
instance SerdeType Point where
  serdeTag _ = pointTag
  serdeEncode (Point x y) =
    encodeField (serdeEncode x) <> encodeField (serdeEncode y)
  serdeDecode bytes = do
    fields <- decodeFields bytes
    case fields of
      [xField, yField] -> Point <$> serdeDecode xField <*> serdeDecode yField
      _ -> Left "Point payload must contain exactly two fields"

-- | Build an encrypted serializer from an explicit key.
encryptedSerializerFor :: ByteString -> Either SerdeError EncryptedSerializer
encryptedSerializerFor key = do
  aesKey <- mkAESKey key
  pure (EncryptedSerializer (newAesCipher aesKey) defaultSerde)

-- | Flip one byte of a payload, so a test can tamper with a ciphertext or its
-- authentication tag.
flipByteAt :: Int -> ByteString -> ByteString
flipByteAt position bytes =
  let (before, after) = ByteString.splitAt position bytes
   in case ByteString.uncons after of
        Nothing -> bytes
        Just (byte, rest) ->
          before <> ByteString.singleton (byte `xor` 0xff) <> rest

-- | Whether a read failed because its ciphertext could not be decrypted.
isDecryptionFailure :: Either SerdeError a -> Bool
isDecryptionFailure = \case
  Left (DecryptionFailed _) -> True
  _ -> False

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

    it "reports an unsupported cipher for an unknown +rot13 suffix" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plaintext = "secret" :: Text.Text
              written = encryptedDumpsTyped serde plaintext
              innerTag =
                Text.dropEnd
                  (Text.length "+aes")
                  (unTypeTag (typedTag written))
              tampered =
                TypedValue
                  (TypeTag (innerTag <> "+rot13"))
                  (typedPayload written)
          ( encryptedLoadsTyped serde tampered
              :: IO (Either SerdeError Text.Text)
            )
            `shouldReturn` Left (UnsupportedCipher "rot13")

    it "reports a decryption failure for a payload shorter than 28 bytes" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let short =
                TypedValue
                  (TypeTag "str+aes")
                  (ByteString8.pack "short")
          result <-
            ( encryptedLoadsTyped serde short
                :: IO (Either SerdeError Text.Text)
              )
          result `shouldSatisfy` isDecryptionFailure

    it "rejects a bad authentication tag" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plaintext = "secret" :: Text.Text
              written = encryptedDumpsTyped serde plaintext
              tampered =
                TypedValue
                  (typedTag written)
                  (flipByteAt 12 (typedPayload written))
          result <-
            ( encryptedLoadsTyped serde tampered
                :: IO (Either SerdeError Text.Text)
              )
          result `shouldSatisfy` isDecryptionFailure

    it "rejects a flipped ciphertext byte" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right serde -> do
          let plaintext = "secret" :: Text.Text
              written = encryptedDumpsTyped serde plaintext
              payload = typedPayload written
              tampered =
                TypedValue
                  (typedTag written)
                  (flipByteAt (ByteString.length payload - 1) payload)
          result <-
            ( encryptedLoadsTyped serde tampered
                :: IO (Either SerdeError Text.Text)
              )
          result `shouldSatisfy` isDecryptionFailure

  describe "encryptedWithAllowlist" $ do
    it "returns a new serializer with the same cipher and merged allowlist" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right strict -> do
          let widened = encryptedWithAllowlist (Set.singleton pointTag) strict
          encryptedCipher widened `shouldBe` encryptedCipher strict
          serdeConfig (encryptedInner widened)
            `shouldNotBe` serdeConfig (encryptedInner strict)
          encryptedLoadsTyped widened
            (encryptedDumpsTyped widened (Point 3 4))
            `shouldReturn` Right (Point 3 4)

    it "keeps the original serializer blocking the added tag" $
      case encryptedSerializerFor (ByteString8.pack "1234567890123456") of
        Left reason -> expectationFailure ("valid key rejected: " <> show reason)
        Right strict -> do
          let widened = encryptedWithAllowlist (Set.singleton pointTag) strict
              written = encryptedDumpsTyped widened (Point 3 4)
          encryptedLoadsTyped strict written
            `shouldReturn` (Left (BlockedType pointTag) :: Either SerdeError Point)

