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
--
-- 'uuid7' reads the clock and never goes back: a clock that has not moved past
-- the last millisecond issued reuses that millisecond with the next counter.
-- 'uuid7FromNanos' always writes the millisecond of the timestamp it is given;
-- it continues the counter only when that millisecond is the last one issued.
module LangChain.Core.Tracers.Stream.Uuid
  ( uuid7
  , uuid7FromNanos
  , Uuid7State (..)
  , uuid7Step
  , uuid7Text
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showHex)
import System.IO.Unsafe (unsafePerformIO)
import System.Random (randomRIO)

-- | The generator state: the last millisecond issued and the 42-bit counter
-- within it.
data Uuid7State = Uuid7State
  { uuid7LastMs :: Integer
  , uuid7Counter :: Integer
  }
  deriving (Eq, Show)

-- | The process-wide generator state.
{-# NOINLINE uuid7State #-}
uuid7State :: MVar Uuid7State
uuid7State = unsafePerformIO (newMVar (Uuid7State 0 0))

-- | One step of the generator, without effects.
--
-- The arguments are whether the timestamp is explicit, the millisecond asked
-- for, a fresh 42-bit seed whose top bit is zero, and the state. The result is
-- the millisecond and counter to write, and the next state. A millisecond past
-- the last one starts it with the seed. The same millisecond continues the
-- counter, and a full counter advances the millisecond by one and restarts at
-- the seed. An earlier millisecond is kept as is when explicit, with the seed
-- and the state unchanged; from the clock it is replaced by the last
-- millisecond, so the identifiers of 'uuid7' never decrease.
uuid7Step :: Bool -> Integer -> Integer -> Uuid7State -> ((Integer, Integer), Uuid7State)
uuid7Step explicit ms seed st@(Uuid7State lastMs counter)
  | ms > lastMs = fresh ms
  | ms < lastMs && explicit = ((ms, seed), st)
  | counter + 1 >= 2 ^ (42 :: Int) = fresh (lastMs + 1)
  | otherwise = let next = Uuid7State lastMs (counter + 1) in ((lastMs, counter + 1), next)
  where
    fresh m = ((m, seed), Uuid7State m seed)

-- | A random counter seed of 42 bits whose top bit is zero.
randomSeed :: IO Integer
randomSeed = randomRIO (0, 2 ^ (41 :: Int) - 1)

-- | Generate a UUIDv7 for the current time. Successive calls in one process
-- are strictly increasing.
uuid7 :: IO Text
uuid7 = do
  t <- getPOSIXTime
  generate False (floor (realToFrac t * (1000000000 :: Double)))

-- | Generate a UUIDv7 for a Unix timestamp in nanoseconds. The first 48 bits
-- hold the milliseconds of that timestamp, then the version nibble @7@, 12
-- counter bits, the RFC 9562 variant @10@, 30 counter bits and 32 random bits.
uuid7FromNanos :: Integer -> IO Text
uuid7FromNanos = generate True

-- | Draw the seed and the random bits, step the shared state and write the
-- identifier.
generate :: Bool -> Integer -> IO Text
generate explicit nanos = do
  seed <- randomSeed
  rand32 <- randomRIO (0, 2 ^ (32 :: Int) - 1)
  (ms, counter) <- modifyMVar uuid7State $ \st ->
    let (out, st') = uuid7Step explicit (nanos `div` 1000000) seed st
     in pure (st', out)
  pure (uuid7Text ms counter rand32)

-- | The canonical text of the identifier of a millisecond, a 42-bit counter
-- and 32 random bits.
uuid7Text :: Integer -> Integer -> Integer -> Text
uuid7Text ms counter rand32 =
  T.pack (a ++ "-" ++ b ++ "-" ++ c ++ "-" ++ d ++ "-" ++ e)
  where
    value =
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
