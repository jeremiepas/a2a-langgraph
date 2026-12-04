-- | The tests of the Server-Sent Events encoder and chunk reassembly of the Agent2Agent (A2A)
-- protocol.
module Network.A2A.Internal.SseSpec (spec) where

import Data.ByteString.Builder (toLazyByteString)
import Network.A2A.Internal.Sse (encodeEvent, feed)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the SSE encoder and feed.
spec :: Spec
spec = describe "Network.A2A.Internal.Sse" $ do
  it "writes data: with the document and a blank line" $
    toLazyByteString (encodeEvent "{\"jsonrpc\":\"2.0\"}")
      `shouldBe` "data: {\"jsonrpc\":\"2.0\"}\n\n"

  it "feeds two events in one chunk and joins two data lines" $ do
    let (events, pending) = feed "" "data: {\"a\": 1}\n\ndata: first\ndata: second\n\n"
    events `shouldBe` ["{\"a\": 1}", "first\nsecond"]
    pending `shouldBe` ""

  it "An event split across two chunks is reassembled: reassembles an event split across two chunks" $ do
    let (first, pending) = feed "" "data: {\"a\":"
        (second, rest) = feed pending " 1}\n\n"
    first `shouldBe` []
    pending `shouldBe` "data: {\"a\":"
    second `shouldBe` ["{\"a\": 1}"]
    rest `shouldBe` ""

  it "drops carriage returns and reads CRLF line endings" $ do
    let (events, pending) = feed "" "data: one\r\n\r\ndata: two\r\n\r\n"
    events `shouldBe` ["one", "two"]
    pending `shouldBe` ""

  it "ignores non-data fields and keeps the incomplete tail" $ do
    let (events, pending) = feed "" "event: message\nid: 7\ndata: kept\n\ndata: unfinished"
    events `shouldBe` ["kept"]
    pending `shouldBe` "data: unfinished"
