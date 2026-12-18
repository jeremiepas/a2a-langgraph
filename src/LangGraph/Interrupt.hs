-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Interrupts: the identifier of an interrupt, derived from the namespace and
-- the slot of the interrupt, and the context in which a node handles its
-- interrupts when the graph resumes.
--
-- An interrupt is not a failure of its task. When several tasks of one step
-- interrupt, the task runner does not cancel their siblings: it waits for the
-- other tasks, collects every interrupt into one and persists each interrupt
-- value together with the resume writes of its task. The answer slot of the
-- 'InterruptContext' numbers the interrupts of a task from @0@; the task runner
-- resets it to @0@ before a retry when the task carries its context, so a
-- retried attempt gets the same answers again.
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
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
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
-- the answers recorded for the interrupts of the task in slot order, the resume
-- values supplied by identifier, the slot of the next interrupt to handle, and
-- the action that records the answers of the interrupts handled so far on the
-- resume channel.
data InterruptContext = InterruptContext
  { -- | The namespace of the task in which the interrupts occur.
    interruptNamespace :: Text
  , -- | The answers recorded for the interrupts of the task, in slot order.
    interruptAnswers :: TVar [Value]
  , -- | The resume values supplied by identifier, keyed by the identifier of
    --   the interrupt (see 'interruptId'). An interrupt is resolved by its
    --   identifier before falling back to the answer slot order.
    interruptResumeById :: Map Text Value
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
-- the slot are recorded on the resume channel. The answer is resolved by the
-- identifier of the interrupt before falling back to the answer slot order.
-- Otherwise a 'GraphInterrupt' carrying one interrupt is thrown, whose
-- identifier is the identifier of the namespace and the slot.
interrupt :: InterruptContext -> Value -> IO Value
interrupt context value = do
  (slot, answers) <- atomically $ do
    nextSlot <- readTVar (interruptAnswerSlot context)
    writeTVar (interruptAnswerSlot context) (nextSlot + 1)
    let slot = nextSlot
    answers <- readTVar (interruptAnswers context)
    pure (slot, answers)
  let namespace = interruptNamespace context
      byId = interruptResumeById context
      identifier = interruptId namespace slot
  case resolveAnswer slot answers byId namespace of
    Just resumeValue -> do
      interruptRecordAnswer context (resolvedPrefix slot answers byId namespace)
      pure resumeValue
    Nothing ->
      throw
        (GraphInterrupt
          [ -- The interrupt carries the prompt value, the identifier of the
            -- namespace and slot, and no response schema. The constructor is
            -- called positionally because the 'interruptId' field accessor
            -- would collide with the 'interruptId' function of this module.
            Interrupt
              value
              (Just identifier)
              Nothing
            ])

-- | Resolve the answer of the interrupt at @slot@.
--
-- The answer is resolved by the identifier of the interrupt (see
-- 'interruptId') before falling back to the answer recorded in slot order.
-- 'Nothing' is returned when no answer is recorded for the interrupt.
resolveAnswer :: Int -> [Value] -> Map Text Value -> Text -> Maybe Value
resolveAnswer slot answers byId namespace =
  case Map.lookup (interruptId namespace slot) byId of
    Just v -> Just v
    Nothing
      | slot < length answers -> Just (answers !! slot)
      | otherwise -> Nothing

-- | The answers of the interrupts handled so far, each resolved by identifier
--   before the answer slot order.
resolvedPrefix :: Int -> [Value] -> Map Text Value -> Text -> [Value]
resolvedPrefix slot answers byId namespace =
  mapMaybe (\i -> resolveAnswer i answers byId namespace) [0 .. slot]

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
