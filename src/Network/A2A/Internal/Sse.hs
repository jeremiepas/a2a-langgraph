-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | Server-Sent Events, as far as the Agent2Agent (A2A) protocol uses them: every event is one
-- @data:@ field that holds a JSON document.
module Network.A2A.Internal.Sse
  ( encodeEvent
  , feed
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, lazyByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS

-- | One event whose data is the given document. The document must hold no line break, which is
-- true of what 'Data.Aeson.encode' gives.
encodeEvent :: LBS.ByteString -> Builder
encodeEvent document = byteString "data: " <> lazyByteString document <> byteString "\n\n"

-- | @feed pending chunk@: the data of every event that is complete once the chunk is added to what
-- was pending, and what is still pending. Carriage returns are dropped, so both line endings are
-- read. Fields other than @data@ and comments are ignored; the @data@ lines of one event are
-- joined with a line break.
feed :: ByteString -> ByteString -> ([ByteString], ByteString)
feed pending chunk = go [] (pending <> BC.filter (/= '\r') chunk)
  where
    go found buffer = case BS.breakSubstring "\n\n" buffer of
      (_, rest) | BS.null rest -> (reverse found, buffer)
      (block, rest) -> go (maybe found (: found) (eventData block)) (BS.drop 2 rest)

    eventData block = case [value line | line <- BC.lines block, "data:" `BS.isPrefixOf` line] of
      [] -> Nothing
      values -> Just (BS.intercalate "\n" values)

    value line =
      let text = BS.drop 5 line
       in if " " `BS.isPrefixOf` text then BS.drop 1 text else text
