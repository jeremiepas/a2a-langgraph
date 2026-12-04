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
module LangGraph.Checkpoint.Serde.Encrypted
  ( -- * Keys
    AESKey
  , aesKeyBytes
  , mkAESKey

    -- * Ciphers
  , AesCipher (..)
  , newAesCipher
  , aesCipherFromEnv
  ) where

import Crypto.Cipher.AES (AES128, AES192, AES256)
import Crypto.Cipher.Types (Cipher (cipherInit))
import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import LangGraph.Checkpoint.Serde.Base (SerdeError (..))
import System.Environment (lookupEnv)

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
