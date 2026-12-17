{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | A channel kind whose stored form has no 'SerdeType' instance.
--
-- This module defers its type errors, so that the rejection of the kind below
-- is reported as a 'Control.Exception.TypeError' at run time instead of
-- failing the build. It is kept apart so that no other test is affected.
module LangGraph.Channels.MissingSerde (missingSerdeAccepted) where

import Control.Exception (TypeError, evaluate, try)
import Data.Proxy (Proxy (Proxy))
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelRead
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Checkpoint.Serde.Base (serdeTag)

-- | A stored form with no 'SerdeType' instance.
data Opaque

-- | A kind whose stored form is 'Opaque', so GHC must reject its 'Channel'
--   instance for the missing 'SerdeType' superclass.
newtype NoSerde = NoSerde ()

instance Channel NoSerde where
  type ChannelValue NoSerde = ()
  type ChannelUpdate NoSerde = ()
  type ChannelStored NoSerde = Opaque
  channelUpdate c _ = Right (c, False)
  channelRead (NoSerde v) = Right v
  channelStored _ = Nothing
  channelRestore c _ = c

-- | Force the 'SerdeType' superclass of a 'Channel' dictionary.
probe :: forall c. Channel c => Proxy c -> ()
probe _ = serdeTag (Proxy :: Proxy (ChannelStored c)) `seq` ()

-- | Whether the kind that lacks a 'SerdeType' instance was accepted; 'False'
--   means GHC rejected it.
missingSerdeAccepted :: IO Bool
missingSerdeAccepted = do
  result <- try (evaluate (probe (Proxy :: Proxy NoSerde)))
  return $ case result of
    Left (_ :: TypeError) -> False
    Right () -> True
