module LangChain.Core.Callbacks.StdOutSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * A chain start and end are printed

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import LangChain.Core.Callbacks.Base
  ( CallbackEvent (..)
  , CallbackHandler (..)
  , EventMeta (..)
  )
import LangChain.Core.Callbacks.StdOut (stdOutHandler)
import LangChain.Core.Callbacks.TestSupport (captureStdout, emptyEventMeta)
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
          (EvChainStart emptyEventMeta (object ["name" .= ("My chain" :: Text)]) (object []))
        handlerOn handler (EvChainEnd emptyEventMeta (object []))
      output
        `shouldBe` ( "\n\n\ESC[1m> Entering new My chain chain...\ESC[0m\n"
                       <> "\n\ESC[1m> Finished chain.\ESC[0m\n"
                   )

    it "prints the <unknown> name when the event carries none" $ do
      (_, output) <- captureStdout $
        handlerOn
          (stdOutHandler Nothing)
          (EvChainStart emptyEventMeta Null (object []))
      output
        `shouldBe` ("\n\n\ESC[1m> Entering new <unknown> chain...\ESC[0m\n" :: Text)

    it "takes the serialized name before the last element of its identifier" $ do
      (_, output) <- captureStdout $ do
        let handler = stdOutHandler Nothing
        handlerOn handler
          (EvChainStart emptyEventMeta (object ["name" .= ("Serialized" :: Text)]) Null)
        handlerOn handler
          (EvChainStart emptyEventMeta (object ["id" .= (["package", "Last"] :: [Text])]) Null)
      output
        `shouldBe` ( "\n\n\ESC[1m> Entering new Serialized chain...\ESC[0m\n"
                       <> "\n\n\ESC[1m> Entering new Last chain...\ESC[0m\n"
                   )

    it "prints the tool output with its observation prefix and LLM prefix" $ do
      (_, output) <- captureStdout $
        handlerOn
          (stdOutHandler Nothing)
          ( EvToolEnd
              emptyEventMeta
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
              emptyEventMeta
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
          (EvAgentAction emptyEventMeta (object ["log" .= ("I should search" :: Text)]))
        handlerOn handler
          (EvAgentFinish emptyEventMeta (object ["log" .= ("Final answer" :: Text)]))
      output `shouldBe` ("I should searchFinal answer\n" :: Text)

    it "prints a text event with the default colour" $ do
      (_, output) <- captureStdout $
        handlerOn (stdOutHandler Nothing) (EvText emptyEventMeta "hello")
      output `shouldBe` ("hello" :: Text)

    it "wraps the text in the colour given to the handler" $ do
      (_, output) <- captureStdout $
        handlerOn (stdOutHandler (Just "blue")) (EvText emptyEventMeta "hello")
      output `shouldBe` ("\ESC[36;1m\ESC[1;3mhello\ESC[0m" :: Text)


