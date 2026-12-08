-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE ScopedTypeVariables #-}

-- | The AES cipher that the encrypted serializer wraps around the typed
-- serializer.
--
-- A key is created with 'mkAESKey' from an explicit byte string or with
-- 'aesCipherFromEnv' from the @LANGGRAPH_AES_KEY@ environment variable. A key
-- must be 16, 24 or 32 bytes long; another length is a 'SerdeConfigError'
-- before any value is written. 'newAesCipher' turns a validated key into the
-- cipher named @aes@, whose GCM mode is used by the encrypted serializer.
-- 'encryptedDumpsTyped' writes a value under the inner tag with a @+aes@
-- suffix; its payload is @nonce || authentication tag || ciphertext@, made of
-- a 12-byte GCM nonce, a 16-byte authentication tag and the ciphertext.
-- 'encryptedLoadsTyped' reads it back, delegating a tag without @+@ unchanged
-- to the inner serializer.
module LangGraph.Checkpoint.Serde.Encrypted
  ( -- * Keys
    AESKey
  , aesKeyBytes
  , mkAESKey

    -- * Ciphers
  , AesCipher (..)
  , newAesCipher
  , aesCipherFromEnv

    -- * Encrypted serializer
  , EncryptedSerializer (..)
  , encryptedDumpsTyped
  , encryptedLoadsTyped
  , encryptedWithAllowlist
  ) where

import Crypto.Cipher.AES (AES128, AES192, AES256)
import Crypto.Cipher.Types
  ( AEADMode (AEAD_GCM)
  , AuthTag (..)
  , Cipher (cipherInit)
  , aeadInit
  , aeadSimpleDecrypt
  , aeadSimpleEncrypt
  )
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError (..)
  , SerdeType (serdeTag)
  , TypeTag (..)
  , TypedValue (..)
  , dumpsTyped
  , withAllowedTags
  )
import LangGraph.Checkpoint.Serde.EventHooks (Serde (..), loadsTypedIO)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | A validated AES key together with the block cipher it initializes.
--
-- The constructor is hidden so a key always has one of the three accepted
-- lengths. 'aesKeyBytes' exposes the bytes a caller supplied.
data AESKey = AESKey
  { -- | The bytes of the key, whose length is 16, 24 or 32.
    aesKeyBytes :: !ByteString
  , -- | The AES block cipher of the key, ready for the GCM mode.
    aesKeyBlock :: !AesBlock
  }

-- | Two keys are equal when they hold the same bytes.
instance Eq AESKey where
  left == right = aesKeyBytes left == aesKeyBytes right

-- | A key is shown by its length, never by its secret bytes.
instance Show AESKey where
  show key =
    "AESKey {aesKeyBytes = <"
      <> show (ByteString.length (aesKeyBytes key))
      <> " bytes>}"

-- | The AES block cipher selected by the key length.
data AesBlock
  = -- | A 16-byte key and its AES-128 block cipher.
    Aes128Block !AES128
  | -- | A 24-byte key and its AES-192 block cipher.
    Aes192Block !AES192
  | -- | A 32-byte key and its AES-256 block cipher.
    Aes256Block !AES256

-- | Build an AES key from explicit bytes.
--
-- A key of 16, 24 or 32 bytes is accepted. Any other length is a
-- 'SerdeConfigError' whose message names the three accepted lengths.
mkAESKey :: ByteString -> Either SerdeError AESKey
mkAESKey bytes =
  case ByteString.length bytes of
    16 ->
      case (cipherInit bytes :: CryptoFailable AES128) of
        CryptoPassed cipher -> Right (AESKey bytes (Aes128Block cipher))
        CryptoFailed failure -> invalidCipherMessage failure
    24 ->
      case (cipherInit bytes :: CryptoFailable AES192) of
        CryptoPassed cipher -> Right (AESKey bytes (Aes192Block cipher))
        CryptoFailed failure -> invalidCipherMessage failure
    32 ->
      case (cipherInit bytes :: CryptoFailable AES256) of
        CryptoPassed cipher -> Right (AESKey bytes (Aes256Block cipher))
        CryptoFailed failure -> invalidCipherMessage failure
    actualLength ->
      Left (SerdeConfigError (invalidKeyLengthMessage actualLength))
  where
    invalidCipherMessage failure =
      Left
        ( SerdeConfigError
            ("AES key is invalid: " <> Text.pack (show failure))
        )

-- | The message of a key whose length is outside 16, 24 and 32 bytes.
invalidKeyLengthMessage :: Int -> Text
invalidKeyLengthMessage actualLength =
  "AES key must be 16, 24 or 32 bytes long; got "
    <> Text.pack (show actualLength)
    <> " bytes"

-- | The AES cipher used by the encrypted serializer.
data AesCipher = AesCipher
  { -- | The stable name of the cipher, @aes@.
    aesCipherName :: !Text
  , -- | The key the cipher uses.
    aesCipherKey :: !AESKey
  }
  deriving stock (Eq, Show)

-- | Build the cipher named @aes@ from a validated key.
newAesCipher :: AESKey -> AesCipher
newAesCipher key =
  AesCipher
    { aesCipherName = aesCipherNameFor (aesKeyBlock key)
    , aesCipherKey = key
    }

-- | The stable name of the GCM cipher built on an AES block cipher.
aesCipherNameFor :: AesBlock -> Text
aesCipherNameFor (Aes128Block _) = "aes"
aesCipherNameFor (Aes192Block _) = "aes"
aesCipherNameFor (Aes256Block _) = "aes"

-- | The environment variable that holds an AES key.
aesKeyEnvVar :: String
aesKeyEnvVar = "LANGGRAPH_AES_KEY"

-- | Build an AES cipher from the @LANGGRAPH_AES_KEY@ environment variable.
--
-- A missing variable or a value whose UTF-8 bytes are not 16, 24 or 32 long
-- is a 'SerdeConfigError'.
aesCipherFromEnv :: IO (Either SerdeError AesCipher)
aesCipherFromEnv = do
  keyValue <- lookupEnv aesKeyEnvVar
  pure $ case keyValue of
    Nothing ->
      Left
        ( SerdeConfigError
            ("missing environment variable " <> Text.pack aesKeyEnvVar)
        )
    Just value ->
      newAesCipher
        <$> mkAESKey (TextEncoding.encodeUtf8 (Text.pack value))

-- | A cipher wrapped around an inner serializer.
--
-- The cipher encrypts the payload of a write and names the @+@ suffix of its
-- tag: a written value carries the inner tag followed by @+aes@. The inner
-- serializer reads plain values and the decrypted payload, and it keeps the
-- allowlist that 'encryptedWithAllowlist' widens.
data EncryptedSerializer = EncryptedSerializer
  { -- | The cipher that encrypts each payload.
    encryptedCipher :: !AesCipher
  , -- | The serializer behind the cipher.
    encryptedInner :: !Serde
  }

-- | Write a value encrypted under the @+aes@ tag.
--
-- The tag is the inner tag followed by @+aes@, and the payload is a fresh
-- 12-byte nonce, the 16-byte GCM authentication tag and the ciphertext. The
-- nonce is drawn from the system random generator.
encryptedDumpsTyped :: SerdeType a => EncryptedSerializer -> a -> TypedValue
encryptedDumpsTyped serde value =
  let inner = dumpsTyped value
      (cipherName, payload) =
        aesEncrypt (encryptedCipher serde) (typedPayload inner)
   in TypedValue
        { typedTag = TypeTag (unTypeTag (typedTag inner) <> "+" <> cipherName)
        , typedPayload = payload
        }
{-# NOINLINE encryptedDumpsTyped #-}

-- | Read a value written by 'encryptedDumpsTyped' or by the inner serializer.
--
-- A tag without @+@ delegates unchanged to the inner serializer, so data
-- written before encryption was enabled still loads. A tag with an unknown
-- cipher name is 'UnsupportedCipher'; a tag for another type is
-- 'UnknownTypeTag'; a short payload or one whose authentication tag does not
-- verify is 'DecryptionFailed'.
encryptedLoadsTyped
  :: forall a. SerdeType a
  => EncryptedSerializer
  -> TypedValue
  -> IO (Either SerdeError a)
encryptedLoadsTyped serde typed =
  case splitEncryptedTag (typedTag typed) of
    Nothing -> loadsTypedIO (encryptedInner serde) typed
    Just (innerTag, cipherName)
      | cipherName /= aesCipherName (encryptedCipher serde) ->
          pure (Left (UnsupportedCipher cipherName))
      | innerTag /= serdeTag (Proxy @a) ->
          pure (Left (UnknownTypeTag (typedTag typed)))
      | otherwise ->
          case decryptPayload (encryptedCipher serde) (typedPayload typed) of
            Left reason -> pure (Left reason)
            Right plaintext ->
              loadsTypedIO
                (encryptedInner serde)
                TypedValue
                  { typedTag = innerTag
                  , typedPayload = plaintext
                  }

-- | Return a new encrypted serializer that also accepts the given tags.
--
-- The cipher is copied from the original serializer, and the tags are merged
-- into the inner serializer's allowlist. The original serializer keeps its
-- own allowlist, so a blocked type stays blocked on it.
encryptedWithAllowlist
  :: Set TypeTag
  -> EncryptedSerializer
  -> EncryptedSerializer
encryptedWithAllowlist extraTags serde =
  EncryptedSerializer
    { encryptedCipher = encryptedCipher serde
    , encryptedInner =
        inner
          { serdeConfig =
              withAllowedTags extraTags (serdeConfig inner)
          }
    }
  where
    inner = encryptedInner serde

-- | Split an encrypted tag into its inner tag and cipher name at the last
-- @+@. A tag without @+@ has no encrypted part.
splitEncryptedTag :: TypeTag -> Maybe (TypeTag, Text)
splitEncryptedTag tag =
  case Text.breakOnEnd "+" (unTypeTag tag) of
    ("", _) -> Nothing
    (prefix, cipherName) ->
      Just (TypeTag (Text.dropEnd 1 prefix), cipherName)

-- | The length of the GCM nonce, in bytes.
nonceLength :: Int
nonceLength = 12

-- | The length of the GCM authentication tag, in bytes.
authTagLength :: Int
authTagLength = 16

-- | Encrypt a payload with a fresh random nonce.
--
-- The result pairs the cipher name with @nonce || tag || ciphertext@.
aesEncrypt :: AesCipher -> ByteString -> (Text, ByteString)
aesEncrypt cipher plaintext =
  ( aesCipherName cipher
  , encryptWith (aesKeyBlock (aesCipherKey cipher)) nonce plaintext
  )
  where
    nonce = unsafePerformIO (freshNonce cipher)
{-# NOINLINE aesEncrypt #-}

-- | Draw a fresh GCM nonce for a cipher.
freshNonce :: AesCipher -> IO ByteString
freshNonce _ = getRandomBytes nonceLength
{-# NOINLINE freshNonce #-}

-- | Encrypt a payload and prefix it with the nonce and authentication tag.
encryptWith :: AesBlock -> ByteString -> ByteString -> ByteString
encryptWith block nonce plaintext =
  case block of
    Aes128Block cipher -> encryptGcm cipher
    Aes192Block cipher -> encryptGcm cipher
    Aes256Block cipher -> encryptGcm cipher
  where
    encryptGcm cipher =
      case aeadInit AEAD_GCM cipher nonce of
        CryptoFailed failure ->
          error ("AES-GCM initialization failed: " <> show failure)
        CryptoPassed aead ->
          let (authTag, ciphertext) =
                aeadSimpleEncrypt aead ByteString.empty plaintext authTagLength
           in nonce <> convert (unAuthTag authTag) <> ciphertext

-- | Decrypt a @nonce || tag || ciphertext@ payload.
decryptPayload :: AesCipher -> ByteString -> Either SerdeError ByteString
decryptPayload cipher payload
  | ByteString.length payload < nonceLength + authTagLength =
      Left
        ( DecryptionFailed
            "encrypted payload is shorter than the 28-byte nonce and tag"
        )
  | otherwise =
      let (nonce, rest) = ByteString.splitAt nonceLength payload
          (authTagBytes, ciphertext) = ByteString.splitAt authTagLength rest
       in decryptWith
            (aesKeyBlock (aesCipherKey cipher))
            nonce
            authTagBytes
            ciphertext

-- | Decrypt a ciphertext and verify its authentication tag.
decryptWith
  :: AesBlock
  -> ByteString
  -> ByteString
  -> ByteString
  -> Either SerdeError ByteString
decryptWith block nonce authTagBytes ciphertext =
  case block of
    Aes128Block cipher -> decryptGcm cipher
    Aes192Block cipher -> decryptGcm cipher
    Aes256Block cipher -> decryptGcm cipher
  where
    decryptGcm cipher =
      case aeadInit AEAD_GCM cipher nonce of
        CryptoFailed failure ->
          Left
            ( DecryptionFailed
                ("AES-GCM initialization failed: " <> Text.pack (show failure))
            )
        CryptoPassed aead ->
          case aeadSimpleDecrypt
            aead
            ByteString.empty
            ciphertext
            (AuthTag (convert authTagBytes)) of
            Nothing ->
              Left (DecryptionFailed "authentication tag did not verify")
            Just plaintext -> Right plaintext
