module LangChain.Core.Callbacks.StreamingStdOutSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Tokens are streamed as they arrive

import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  )
import LangChain.Core.Callbacks.StreamingStdOut (streamingStdOutHandler)
import LangChain.Core.Callbacks.TestSupport (captureStdout, emptyEventMeta)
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
          [ EvLlmNewToken emptyEventMeta "a" Nothing
          , EvLlmNewToken emptyEventMeta "b" Nothing
          , EvLlmNewToken emptyEventMeta "c" Nothing
          ]
      output `shouldBe` ("abc" :: Text)
