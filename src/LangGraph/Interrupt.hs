-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Interrupts: the identifier of an interrupt, derived from the namespace and
-- the slot of the interrupt.
module LangGraph.Interrupt (interruptId) where

import Crypto.Hash.SHA256 (hash)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)

-- | The identifier of an interrupt.
--
-- The identifier is the first 32 hex characters of the SHA-256 digest of the
-- namespace and the slot of the interrupt: the namespace alone when the slot is
-- zero, and the namespace, a '|' separator and the slot otherwise. The same
-- namespace and slot give the same identifier, and a different slot gives a
-- different one, so an interrupt can be resumed by its identifier.
interruptId :: Text -> Int -> Text
interruptId namespace slot =
  T.pack (take 32 $ toHex (hash payload))
  where
    ns = T.unpack namespace
    payload = encodeUtf8 (T.pack (if slot == 0 then ns else ns ++ "|" ++ show slot))

-- | The lowercase hexadecimal encoding of a byte string.
toHex :: ByteString -> String
toHex = ByteString.foldl' append ""
  where
    append acc byte =
      acc ++ [hexDigits !! (fromIntegral byte `div` 16), hexDigits !! (fromIntegral byte `mod` 16)]

-- | The lowercase hexadecimal digits.
hexDigits :: String
hexDigits = "0123456789abcdef"
