-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | Monotonic time-ordered UUIDv7 run identifiers.
--
-- The first 48 bits hold the Unix time in milliseconds, then the version
-- nibble @7@, a 42-bit counter, the RFC 9562 variant bits and 32 random bits.
-- Within one millisecond the counter increments by one per call, so successive
-- identifiers are strictly increasing; on overflow the timestamp advances by
-- one millisecond and the counter restarts at a random value with a zero top
-- bit. The text is the canonical lowercase @8-4-4-4-12@ form.
module LangChain.Core.Tracers.Stream.Uuid
  ( uuid7
  , uuid7FromNanos
  , setUuid7State
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, swapMVar)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showHex)
import System.IO.Unsafe (unsafePerformIO)
import System.Random (randomRIO)

-- | The last millisecond issued and the 42-bit counter within it.
{-# NOINLINE uuid7State #-}
uuid7State :: MVar (Integer, Integer)
uuid7State = unsafePerformIO (newMVar (0, 0))

-- | Force the generator state: the last millisecond issued and the 42-bit
-- counter within it. It exists so that a test can drive the counter to its
-- overflow without issuing 2^42 identifiers.
setUuid7State :: Integer -> Integer -> IO ()
setUuid7State ms counter = () <$ swapMVar uuid7State (ms, counter)

-- | A random counter seed of 42 bits whose top bit is zero.
randomSeed :: IO Integer
randomSeed = randomRIO (0, 2 ^ (41 :: Int) - 1)

-- | Generate a UUIDv7 for the current time. Successive calls in one process
-- are strictly increasing.
uuid7 :: IO Text
uuid7 = do
  t <- getPOSIXTime
  uuid7FromNanos (floor (realToFrac t * (1000000000 :: Double)))

-- | Generate a UUIDv7 for a Unix timestamp in nanoseconds. The first 48 bits
-- hold the milliseconds, then the version nibble @7@, 12 counter bits, the
-- RFC 9562 variant @10@, 30 counter bits and 32 random bits. Within one
-- millisecond the 42-bit counter increments; on overflow the millisecond
-- advances and the counter restarts at a random value with a zero top bit.
uuid7FromNanos :: Integer -> IO Text
uuid7FromNanos nanos = do
  seed <- randomSeed
  rand32 <- randomRIO (0, 2 ^ (32 :: Int) - 1)
  (ms, counter) <- modifyMVar uuid7State $ \(lastMs, lastCounter) -> do
    let ms0 = nanos `div` 1000000
        next
          | ms0 > lastMs = (ms0, seed)
          | lastCounter + 1 >= 2 ^ (42 :: Int) = (lastMs + 1, seed)
          | otherwise = (lastMs, lastCounter + 1)
    pure (next, next)
  let value =
        (ms `shiftL` 80)
          .|. (7 `shiftL` 76)
          .|. ((counter `shiftR` 30) `shiftL` 64)
          .|. (2 `shiftL` 62)
          .|. ((counter .&. (2 ^ (30 :: Int) - 1)) `shiftL` 32)
          .|. rand32
      hex = showHex value ""
      digits = replicate (32 - length hex) '0' ++ hex
      (a, r1) = splitAt 8 digits
      (b, r2) = splitAt 4 r1
      (c, r3) = splitAt 4 r2
      (d, e) = splitAt 4 r3
  pure (T.pack (a ++ "-" ++ b ++ "-" ++ c ++ "-" ++ d ++ "-" ++ e))
