-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
-- | Generation of checkpoint identifiers: UUID version 6 strings that sort by time.
module LangGraph.Checkpoint.Id
  ( newCheckpointId
  , newCheckpointIdAt
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import LangGraph.Checkpoint.Base (CheckpointId (..))
import Numeric (showHex)
import System.IO.Unsafe (unsafePerformIO)
import System.Random (randomRIO)

-- | Generate a new checkpoint identifier.
--
-- The identifier is a lowercase UUID version 6 string. Its time field is the
-- current UTC time in intervals of 100 nanoseconds since 1582-10-15, its clock
-- sequence is the given 14-bit value or a random one, its node is random and
-- its variant is RFC 4122. A process-wide guard makes each identifier compare
-- greater than the previous one, so text order is generation order.
newCheckpointId :: Maybe Int -> IO CheckpointId
newCheckpointId clockSeq = do
  time <- getCurrentTime
  newCheckpointIdAt time clockSeq

-- | Generate a checkpoint identifier for a fixed time.
--
-- This is like 'newCheckpointId', but the time field comes from the given
-- 'UTCTime' rather than the current time, which makes it suitable for
-- deterministic tests and fixtures. The process-wide guard still applies, so
-- identifiers generated in call order compare in that order even when the
-- fixed times do not increase. The clock sequence and node still default to
-- random values.
newCheckpointIdAt :: UTCTime -> Maybe Int -> IO CheckpointId
newCheckpointIdAt time clockSeq = do
  timestamp <- monotonicTimestampAt (timestampAt time)
  generateCheckpointId timestamp clockSeq

-- | Build an identifier from a timestamp in 100-nanosecond intervals since
-- 1582-10-15 and the optional 14-bit clock sequence.
generateCheckpointId :: Integer -> Maybe Int -> IO CheckpointId
generateCheckpointId timestamp clockSeq = do
  sequenceNumber <- case clockSeq of
    Just given -> pure (given .&. clockSequenceMask)
    Nothing -> randomRIO (0, clockSequenceMask)
  node <- randomRIO (0, nodeMask)
  pure (CheckpointId (renderCheckpointId timestamp sequenceNumber node))

-- | The number of 100-nanosecond intervals between the UUID epoch (1582-10-15)
-- and the Unix epoch (1970-01-01).
uuidEpochOffset :: Integer
uuidEpochOffset = 0x01B21DD213814000

-- | The 14-bit clock-sequence field.
clockSequenceMask :: Int
clockSequenceMask = 0x3FFF

-- | The 48-bit node field.
nodeMask :: Integer
nodeMask = 0xFFFFFFFFFFFF

-- | The last timestamp handed out by this process, if any.
lastTimestamp :: MVar (Maybe Integer)
lastTimestamp = unsafePerformIO (newMVar Nothing)
{-# NOINLINE lastTimestamp #-}

-- | The given time in 100-nanosecond intervals since 1582-10-15.
timestampAt :: UTCTime -> Integer
timestampAt time =
  let unixIntervals = floor (toRational (utcTimeToPOSIXSeconds time) * 10000000)
   in unixIntervals + uuidEpochOffset

-- | The timestamp for the next identifier at a given time, strictly greater
-- than the last one this process handed out.
--
-- The update runs under the process-global 'lastTimestamp' lock, so two
-- identifiers generated within the same 100-nanosecond interval, or after the
-- clock moves backwards, still compare in generation order.
monotonicTimestampAt :: Integer -> IO Integer
monotonicTimestampAt now =
  modifyMVar lastTimestamp $ \latest ->
    let next = case latest of
          Just previous | now <= previous -> previous + 1
          _ -> now
     in pure (Just next, next)

-- | Pack the timestamp, clock sequence and node into the UUIDv6 string form.
renderCheckpointId :: Integer -> Int -> Integer -> Text
renderCheckpointId timestamp clockSeq node =
  Text.intercalate
    "-"
    [ hex 8 high
    , hex 4 middle
    , hex 4 lowAndVersion
    , hex 4 clock
    , hex 12 (node .&. nodeMask)
    ]
  where
    time = timestamp .&. ((1 `shiftL` 60) - 1)
    high = (time `shiftR` 28) .&. 0xFFFFFFFF
    middle = (time `shiftR` 12) .&. 0xFFFF
    lowAndVersion = (0x6 `shiftL` 12) .|. (time .&. 0x0FFF)
    clock = 0x8000 .|. (fromIntegral clockSeq .&. fromIntegral clockSequenceMask)

-- | Render an integer as a fixed-width, zero-padded lowercase hexadecimal text.
hex :: Int -> Integer -> Text
hex width value =
  Text.justifyRight width '0' (Text.pack (showHex value ""))
