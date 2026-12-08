module LangChain.Core.Callbacks.StreamingStdOutSpec (spec) where

import Control.Exception (finally)
import qualified Data.ByteString as ByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  , RunId (..)
  )
import LangChain.Core.Callbacks.StreamingStdOut (streamingStdOutHandler)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, hFlush, openBinaryTempFile, stdout)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the streaming standard-output handler: the three tokens
-- @a@, @b@ and @c@ are written to standard output one after the other.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.StreamingStdOut" $ do
  describe "streamingStdOutHandler" $ do
    it "writes abc for the tokens a, b and c and flushes after each" $ do
      (_, output) <- captureStdout $
        mapM_
          (handlerOn streamingStdOutHandler)
          [ EvLlmNewToken sampleMeta "a" Nothing
          , EvLlmNewToken sampleMeta "b" Nothing
          , EvLlmNewToken sampleMeta "c" Nothing
          ]
      output `shouldBe` ("abc" :: Text)

-- | The metadata of a sample run with the scenario identifier and no tags or
-- metadata.
sampleMeta :: EventMeta
sampleMeta =
  EventMeta
    { eventRunId = RunId "00000000-0000-0000-0000-000000000007"
    , eventParentRunId = Nothing
    , eventTags = []
    , eventMetadata = Map.empty
    }

-- | Run an action with standard output redirected to a temporary file, and
-- answer the action result together with the captured text.
captureStdout :: IO a -> IO (a, Text)
captureStdout action = do
  temporaryDirectory <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporaryDirectory "streaming-stdout-spec"
  previous <- hDuplicate stdout
  hDuplicateTo handle stdout
  result <- action `finally` do
    hFlush stdout
    hDuplicateTo previous stdout
    hClose previous
    hClose handle
  bytes <- ByteString.readFile path
  removeFile path
  pure (result, TextEncoding.decodeUtf8 bytes)
