module LangChain.Core.Callbacks.StdOutSpec (spec) where

import Control.Exception (finally)
import Data.Aeson (Value (..), object, (.=))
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
import LangChain.Core.Callbacks.StdOut (stdOutHandler)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, hFlush, openBinaryTempFile, stdout)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the standard-output handler: a chain start and a chain end
-- print the two bold lines, a chain start without a name prints @\<unknown>@,
-- a chain start falls back to the serialized name and then to the last element
-- of its identifier, a tool end prints its output between its two prefixes,
-- an agent action, an agent finish and a text event print their text, and the
-- colour given to the handler wraps the text.
spec :: Spec
spec = describe "LangChain.Core.Callbacks.StdOut" $ do
  describe "stdOutHandler" $ do
    it "prints the bold entering and finished lines for My chain" $ do
      (_, output) <- captureStdout $ do
        let handler = stdOutHandler Nothing
        handlerOn handler
          (EvChainStart sampleMeta (object ["name" .= ("My chain" :: Text)]) (object []))
        handlerOn handler (EvChainEnd sampleMeta (object []))
      output
        `shouldBe` ( "\n\n\ESC[1m> Entering new My chain chain...\ESC[0m\n"
                       <> "\n\ESC[1m> Finished chain.\ESC[0m\n"
                   )

    it "prints the <unknown> name when the event carries none" $ do
      (_, output) <- captureStdout $
        handlerOn
          (stdOutHandler Nothing)
          (EvChainStart sampleMeta Null (object []))
      output
        `shouldBe` ("\n\n\ESC[1m> Entering new <unknown> chain...\ESC[0m\n" :: Text)

    it "takes the serialized name before the last element of its identifier" $ do
      (_, output) <- captureStdout $ do
        let handler = stdOutHandler Nothing
        handlerOn handler
          (EvChainStart sampleMeta (object ["name" .= ("Serialized" :: Text)]) Null)
        handlerOn handler
          (EvChainStart sampleMeta (object ["id" .= (["package", "Last"] :: [Text])]) Null)
      output
        `shouldBe` ( "\n\n\ESC[1m> Entering new Serialized chain...\ESC[0m\n"
                       <> "\n\n\ESC[1m> Entering new Last chain...\ESC[0m\n"
                   )

    it "prints the tool output with its observation prefix and LLM prefix" $ do
      (_, output) <- captureStdout $
        handlerOn
          (stdOutHandler Nothing)
          ( EvToolEnd
              sampleMeta
                { eventMetadata =
                    Map.fromList
                      [ ("observation_prefix", String "Observation: ")
                      , ("llm_prefix", String "Thought: ")
                      ]
                }
              (String "2")
          )
      output `shouldBe` ("\nObservation: 2\nThought: " :: Text)

    it "prints the output of a tool wrapper with its two prefixes" $ do
      (_, output) <- captureStdout $
        handlerOn
          (stdOutHandler Nothing)
          ( EvToolEnd
              sampleMeta
              ( object
                  [ "output" .= ("2" :: Text)
                  , "observation_prefix" .= ("Observation: " :: Text)
                  , "llm_prefix" .= ("Thought: " :: Text)
                  ]
              )
          )
      output `shouldBe` ("\nObservation: 2\nThought: " :: Text)

    it "prints the log of an agent action and an agent finish" $ do
      (_, output) <- captureStdout $ do
        let handler = stdOutHandler Nothing
        handlerOn handler
          (EvAgentAction sampleMeta (object ["log" .= ("I should search" :: Text)]))
        handlerOn handler
          (EvAgentFinish sampleMeta (object ["log" .= ("Final answer" :: Text)]))
      output `shouldBe` ("I should searchFinal answer\n" :: Text)

    it "prints a text event with the default colour" $ do
      (_, output) <- captureStdout $
        handlerOn (stdOutHandler Nothing) (EvText sampleMeta "hello")
      output `shouldBe` ("hello" :: Text)

    it "wraps the text in the colour given to the handler" $ do
      (_, output) <- captureStdout $
        handlerOn (stdOutHandler (Just "blue")) (EvText sampleMeta "hello")
      output `shouldBe` ("\ESC[36;1m\ESC[1;3mhello\ESC[0m" :: Text)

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
  (path, handle) <- openBinaryTempFile temporaryDirectory "stdout-spec"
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
