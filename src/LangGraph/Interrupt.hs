-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Interrupts: the identifier of an interrupt, derived from the namespace and
-- the slot of the interrupt, and the context in which a node handles its
-- interrupts when the graph resumes.
module LangGraph.Interrupt
  ( interrupt
  , interruptId
  , InterruptContext (..)
  ) where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , readTVar
  , writeTVar
  )
import Control.Exception (throw)
import Crypto.Hash.SHA256 (hash)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import LangGraph.Types
  ( GraphError (..)
  , Interrupt (Interrupt)
  , Value
  )

-- | The context in which a node handles its interrupts.
--
-- The context carries the namespace of the task in which the interrupts occur,
-- the answers recorded for the interrupts of the task in slot order, the slot
-- of the next interrupt to handle, and the action that records the answers of
-- the interrupts handled so far on the resume channel.
data InterruptContext = InterruptContext
  { -- | The namespace of the task in which the interrupts occur.
    interruptNamespace :: Text
  , -- | The answers recorded for the interrupts of the task, in slot order.
    interruptAnswers :: TVar [Value]
  , -- | The slot of the next interrupt to handle.
    interruptAnswerSlot :: TVar Int
  , -- | Record the answers of the interrupts handled so far on the resume
    --   channel.
    interruptRecordAnswer :: [Value] -> IO ()
  }

-- | Interrupt the graph, or return the answer recorded for the interrupt.
--
-- The slot of the interrupt is incremented on every call. When an answer is
-- recorded for the slot, it is returned and the answers up to and including
-- the slot are recorded on the resume channel. Otherwise a 'GraphInterrupt'
-- carrying one interrupt is thrown, whose identifier is the identifier of the
-- namespace and the slot.
interrupt :: InterruptContext -> Value -> IO Value
interrupt context value = do
  (slot, answers) <- atomically $ do
    nextSlot <- readTVar (interruptAnswerSlot context)
    writeTVar (interruptAnswerSlot context) (nextSlot + 1)
    let slot = nextSlot
    answers <- readTVar (interruptAnswers context)
    pure (slot, answers)
  if slot < length answers
    then do
      interruptRecordAnswer context (take (slot + 1) answers)
      pure (answers !! slot)
    else
      throw
        (GraphInterrupt
          [ -- The interrupt carries the prompt value, the identifier of the
            -- namespace and slot, and no response schema. The constructor is
            -- called positionally because the 'interruptId' field accessor
            -- would collide with the 'interruptId' function of this module.
            Interrupt
              value
              (Just (interruptId (interruptNamespace context) slot))
              Nothing
            ])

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
