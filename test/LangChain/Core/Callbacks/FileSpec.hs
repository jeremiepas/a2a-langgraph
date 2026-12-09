module LangChain.Core.Callbacks.FileSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * Chain messages are appended to the file
-- * Writing after close fails

import Control.Exception (SomeException, throwIO, try)
import Data.Aeson (Value (String), object)
import Data.Either (isLeft)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import LangChain.Core.Callbacks.Base
  ( CallbackError (..)
  , CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  )
import LangChain.Core.Callbacks.File
  ( FileCallbackHandler (..)
  , fileHandler
  , withFileHandler
  )
import LangChain.Core.Callbacks.TestSupport (emptyEventMeta)
import System.IO (IOMode (AppendMode))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  , shouldThrow
  )

-- | The tests of the file handler: a chain start and a chain end are appended
-- to the temporary file in order while an earlier line is kept, a write after
-- the close fails with 'FileNotOpen', and 'withFileHandler' closes the file
-- when its body returns and when it raises.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.File" $ do
  describe "fileHandler" $ do
    it "appends the entering and finished lines in order in append mode" $
      withSystemTempDirectory "a2a-langgraph-file-spec" $ \directory -> do
        let path = directory ++ "/output.txt"
        TextIO.writeFile path ("earlier line\n" :: Text)
        handler <- fileHandler path AppendMode Nothing
        handlerOn (fileCallback handler)
          (EvChainStart namedMeta (object []) (object []))
        handlerOn (fileCallback handler) (EvChainEnd namedMeta (object []))
        fileHandlerClose handler
        contents <- TextIO.readFile path
        filter (not . Text.null) (Text.lines contents)
          `shouldBe` [ "earlier line"
                     , "> Entering new My chain chain..."
                     , "> Finished chain."
                     ]

    it "raises FileNotOpen when a text event arrives after close" $
      withSystemTempDirectory "a2a-langgraph-file-spec" $ \directory -> do
        let path = directory ++ "/output.txt"
        handler <- fileHandler path AppendMode Nothing
        fileHandlerClose handler
        fileHandlerClosed handler `shouldReturn` True
        handlerOn (fileCallback handler) (EvText emptyEventMeta "after close")
          `shouldThrow` (== FileNotOpen)

  describe "withFileHandler" $ do
    it "closes the file when its body returns" $
      withSystemTempDirectory "a2a-langgraph-file-spec" $ \directory -> do
        let path = directory ++ "/output.txt"
        captured <- newIORef Nothing
        withFileHandler path AppendMode Nothing $ \handler -> do
          writeIORef captured (Just handler)
          handlerOn (fileCallback handler) (EvText emptyEventMeta "hello")
        closed <- closedHandler captured
        closed `shouldBe` True

    it "closes the file when its body raises" $
      withSystemTempDirectory "a2a-langgraph-file-spec" $ \directory -> do
        let path = directory ++ "/output.txt"
        captured <- newIORef Nothing
        result <-
          try
            ( withFileHandler path AppendMode Nothing $ \handler -> do
                writeIORef captured (Just handler)
                throwIO (userError "boom")
            )
            :: IO (Either SomeException ())
        result `shouldSatisfy` isLeft
        closed <- closedHandler captured
        closed `shouldBe` True

-- | The metadata of a sample run whose chain name is @My chain@.
namedMeta :: EventMeta
namedMeta =
  emptyEventMeta
    { eventMetadata = Map.fromList [("name", String "My chain")]
    }

-- | Whether the handler captured by a 'withFileHandler' body was closed.
closedHandler :: IORef (Maybe FileCallbackHandler) -> IO Bool
closedHandler captured = do
  maybeHandler <- readIORef captured
  case maybeHandler of
    Nothing -> expectationFailure "the body received no handler" >> pure False
    Just handler -> fileHandlerClosed handler
