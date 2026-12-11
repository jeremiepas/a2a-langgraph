{-# LANGUAGE OverloadedStrings #-}

-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | The run log handler, its state and its driver.
--
-- The run log is one state document (root output plus one entry per sub-run)
-- streamed as JSON patch operations. Only the @original@ log format is kept: it
-- holds the root identifier, streamed output, final output, name and type, and
-- under @logs@ one entry per sub-run with its identifier, name, type, tags,
-- metadata, start time, streamed output, streamed tokens, final output and end
-- time; the root never appears among the entries. The @original+chat@ format is
-- not ported. 'streamRunLog' is a pull stream: it pulls one chunk of the call
-- per read and yields the handler's patches before the chunk's own, so a
-- consumer that stops reading stops the call.
module LangChain.Core.Tracers.Stream.Log
  ( LogRun (..)
  , LogEntry (..)
  , logEntryJSON
  , runStateJSON
  , formatLogTime
  , LogState (..)
  , emptyLogState
  , LogStreamOptions (..)
  , defaultLogStreamOptions
  , LogStreamHandler (..)
  , newLogStreamHandler
  , RunLogOptions (..)
  , defaultRunLogOptions
  , RunLogError (..)
  , streamRunLog
  , streamRunLogs
  ) where

import Control.Exception (Exception, SomeException, finally, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import LangChain.Core.Tracers.Stream.Event
  ( CallbackHandler
  , RunnableConfig
  , addConfigHandler
  )
import LangChain.Core.Tracers.Stream.Filter (EventFilter, defaultEventFilter, includeRun)
import LangChain.Core.Tracers.Stream.Memory
  ( memoryClose
  , memoryDrain
  , memoryReceive
  , memorySend
  , newMemoryStream
  )
import LangChain.Core.Tracers.Stream.Patch
  ( LogOperation (..)
  , PatchError
  , PatchOp (..)
  , RunLog (..)
  , RunLogPatch (..)
  , addJsonValues
  , combineLog
  , diffValues
  )
import LangChain.Core.Tracers.Stream.Source (Stream (..))

-- | The part of a tracer run the log handler reads.
data LogRun = LogRun
  { lrId :: Text
  -- ^ The run identifier.
  , lrName :: Text
  -- ^ The run name.
  , lrType :: Text
  -- ^ The run type, such as @chain@, @llm@ or @prompt@.
  , lrTags :: [Text]
  -- ^ The tags of the run.
  , lrMetadata :: Map Text Value
  -- ^ The metadata of the run.
  , lrStartTime :: UTCTime
  -- ^ The start time.
  , lrEndTime :: Maybe UTCTime
  -- ^ The end time, once the run has ended.
  , lrOutputs :: Maybe Value
  -- ^ The outputs, once the run has ended.
  }
  deriving (Eq, Show)

-- | One sub-run of the run log.
data LogEntry = LogEntry
  { leId :: Text
  -- ^ The run identifier.
  , leName :: Text
  -- ^ The run name.
  , leType :: Text
  -- ^ The run type.
  , leTags :: [Text]
  -- ^ The tags.
  , leMetadata :: Map Text Value
  -- ^ The metadata.
  , leStartTime :: Text
  -- ^ The start time, as 'formatLogTime' writes it.
  , leStreamedOutput :: [Value]
  -- ^ The streamed output chunks.
  , leStreamedOutputStr :: [Text]
  -- ^ The streamed tokens.
  , leFinalOutput :: Maybe Value
  -- ^ The final output; null until the run ends.
  , leEndTime :: Maybe Text
  -- ^ The end time; null until the run ends.
  }
  deriving (Eq, Show)

-- | The JSON form of an entry; the absent final output and end time are null.
logEntryJSON :: LogEntry -> Value
logEntryJSON e =
  object
    [ "id" .= leId e
    , "name" .= leName e
    , "type" .= leType e
    , "tags" .= leTags e
    , "metadata" .= leMetadata e
    , "start_time" .= leStartTime e
    , "streamed_output" .= leStreamedOutput e
    , "streamed_output_str" .= leStreamedOutputStr e
    , "final_output" .= maybe Null id (leFinalOutput e)
    , "end_time" .= leEndTime e
    ]

-- | The root state a run log starts from: the root identifier, empty streamed
-- output, a null final output, no entry, the root name and the root type.
runStateJSON :: Text -> Text -> Text -> Value
runStateJSON rid name typ =
  object
    [ "id" .= rid
    , "streamed_output" .= ([] :: [Value])
    , "final_output" .= Null
    , "logs" .= object []
    , "name" .= name
    , "type" .= typ
    ]

-- | Write a time as ISO-8601 text with milliseconds and a UTC offset, such as
-- @2023-01-01T00:00:00.000+00:00@.
formatLogTime :: UTCTime -> Text
formatLogTime t = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%3Q" t) <> "+00:00"

-- | What the handler remembers: the root run, the runs seen per name and the
-- key of each run that became an entry.
data LogState = LogState
  { lsRoot :: Maybe Text
  -- ^ The identifier of the first run, the root.
  , lsCounters :: Map Text Int
  -- ^ How many kept runs each name has had.
  , lsKeys :: Map Text Text
  -- ^ The entry key of each kept run identifier.
  }
  deriving (Eq, Show)

-- | The state of a handler that has seen no run.
emptyLogState :: LogState
emptyLogState = LogState Nothing Map.empty Map.empty

-- | The options of the log handler.
data LogStreamOptions = LogStreamOptions
  { lsoFilter :: EventFilter
  -- ^ The filter of the entries; the root is never one.
  , lsoAutoClose :: Bool
  -- ^ Close the stream when the root run ends.
  }

-- | Every run passes and the stream closes with the root run.
defaultLogStreamOptions :: EventFilter -> LogStreamOptions
defaultLogStreamOptions f = LogStreamOptions f True

-- | The run log handler: the three tracer hooks, the patches it produced, the
-- drain of those queued so far, a way to add operations of the driver and the
-- idempotent close of the stream.
data LogStreamHandler = LogStreamHandler
  { onRunCreate :: LogRun -> IO ()
  -- ^ A run starts: the first one replaces the document with the root state,
  -- every kept run adds its entry.
  , onRunUpdate :: LogRun -> IO ()
  -- ^ A run ends: its entry gets its final output and end time.
  , onLlmNewToken :: LogRun -> Text -> Maybe Value -> IO ()
  -- ^ A token of an LLM or chat model run; the chunk, when given, is the
  -- message chunk of a chat model.
  , logStreamPatches :: Stream RunLogPatch
  -- ^ The patches, in the order they were produced.
  , logStreamDrain :: IO [RunLogPatch]
  -- ^ Take every queued patch without waiting.
  , logStreamTap :: Text -> Value -> IO Bool
  -- ^ Tap one output chunk of the run with this identifier: a kept sub-run
  -- queues an @add@ at @/logs/<key>/streamed_output/-@; the root and an
  -- unkept or unknown run queue nothing. The result is 'False' when the
  -- stream is closed, and the caller then stops yielding chunks.
  , logStreamSend :: [LogOperation] -> IO ()
  -- ^ Queue one patch of operations; ignored once the stream is closed.
  , logStreamClose :: IO ()
  -- ^ Close the stream.
  }

-- | The operations of a run start, with the next state. The first run becomes
-- the root and replaces the document; the root is never an entry. A kept run
-- is keyed @name@, @name:2@, @name:3@ by how many kept runs share its name.
createStep :: EventFilter -> LogState -> LogRun -> (LogState, [LogOperation])
createStep flt st run = (st'', rootOps ++ entryOps)
  where
    (st', rootOps) = case lsRoot st of
      Nothing ->
        ( st {lsRoot = Just (lrId run)}
        , [LogOperation PatchReplace "" (Just (runStateJSON (lrId run) (lrName run) (lrType run)))]
        )
      Just _ -> (st, [])
    isRoot = lsRoot st' == Just (lrId run)
    kept = includeRun flt isRoot (lrName run) (lrType run) (lrTags run)
    count = 1 + Map.findWithDefault 0 (lrName run) (lsCounters st')
    key
      | count == 1 = lrName run
      | otherwise = lrName run <> ":" <> T.pack (show count)
    (st'', entryOps)
      | kept =
          ( st'
              { lsCounters = Map.insert (lrName run) count (lsCounters st')
              , lsKeys = Map.insert (lrId run) key (lsKeys st')
              }
          , [LogOperation PatchAdd ("/logs/" <> key) (Just (logEntryJSON (entryOf run)))]
          )
      | otherwise = (st', [])

-- | The entry of a run that has just started.
entryOf :: LogRun -> LogEntry
entryOf run =
  LogEntry
    { leId = lrId run
    , leName = lrName run
    , leType = lrType run
    , leTags = lrTags run
    , leMetadata = lrMetadata run
    , leStartTime = formatLogTime (lrStartTime run)
    , leStreamedOutput = []
    , leStreamedOutputStr = []
    , leFinalOutput = Nothing
    , leEndTime = Nothing
    }

-- | The output of a run as the original schema shows it: the outputs as they
-- are, except that a prompt's @output@ wrapper is removed; null when absent.
standardizedOutputs :: LogRun -> Value
standardizedOutputs run = case lrOutputs run of
  Nothing -> Null
  Just (Object o)
    | lrType run == "prompt"
    , Just v <- KeyMap.lookup "output" o ->
        v
  Just v -> v

-- | Create a handler whose entries pass the filter.
newLogStreamHandler :: LogStreamOptions -> IO LogStreamHandler
newLogStreamHandler opts = do
  queue <- newMemoryStream
  ref <- newIORef emptyLogState
  closedRef <- newIORef False
  let closeQueue = writeIORef closedRef True >> memoryClose queue
      tap rid chunk = do
        closed <- readIORef closedRef
        if closed
          then pure False
          else do
            st <- readIORef ref
            case Map.lookup rid (lsKeys st) of
              Just key | lsRoot st /= Just rid ->
                send [LogOperation PatchAdd ("/logs/" <> key <> "/streamed_output/-") (Just chunk)]
              _ -> pure ()
            pure True
      send [] = pure ()
      send ops = memorySend queue (RunLogPatch ops)
      keyOf run = atomicModifyIORef' ref (\s -> (s, Map.lookup (lrId run) (lsKeys s)))
      create run = do
        ops <- atomicModifyIORef' ref (\s -> createStep (lsoFilter opts) s run)
        send ops
      update run =
        ( do
            mkey <- keyOf run
            case mkey of
              Nothing -> pure ()
              Just key ->
                send
                  [ LogOperation PatchAdd ("/logs/" <> key <> "/final_output") (Just (standardizedOutputs run))
                  , LogOperation PatchAdd ("/logs/" <> key <> "/end_time") (Just (maybe Null (String . formatLogTime) (lrEndTime run)))
                  ]
        )
          `finally` do
            root <- atomicModifyIORef' ref (\s -> (s, lsRoot s))
            if root == Just (lrId run) && lsoAutoClose opts then closeQueue else pure ()
      token run tok mchunk = do
        mkey <- keyOf run
        case mkey of
          Nothing -> pure ()
          Just key ->
            send
              [ LogOperation PatchAdd ("/logs/" <> key <> "/streamed_output_str/-") (Just (String tok))
              , LogOperation PatchAdd ("/logs/" <> key <> "/streamed_output/-") (Just (maybe (String tok) id mchunk))
              ]
  pure
    LogStreamHandler
      { onRunCreate = create
      , onRunUpdate = update
      , onLlmNewToken = token
      , logStreamPatches = Stream (memoryReceive queue)
      , logStreamDrain = memoryDrain queue
      , logStreamTap = tap
      , logStreamSend = send
      , logStreamClose = closeQueue
      }

-- | The options of the run log drivers.
data RunLogOptions = RunLogOptions
  { runLogFilter :: EventFilter
  -- ^ The filter of the entries; the root is never one.
  , runLogWithStreamedOutput :: Bool
  -- ^ Add each root chunk at @/streamed_output/-@.
  , runLogAdd :: Value -> Value -> Maybe Value
  -- ^ The @+@ of two root chunks; 'Nothing' restarts the final output at the
  -- new chunk. The runnables layer passes its own addition.
  , runLogCallbacks :: LogStreamHandler -> CallbackHandler
  -- ^ The bridge from the callback events of a call to the hooks of the log
  -- handler; the driver adds the handler it returns to the configuration.
  }

-- | No filter, the streamed output list on, the structural 'addJsonValues',
-- and a bridge given by the caller.
defaultRunLogOptions :: (LogStreamHandler -> CallbackHandler) -> RunLogOptions
defaultRunLogOptions = RunLogOptions defaultEventFilter True addJsonValues

-- | A patch that did not fit the state while a whole log was being rebuilt.
newtype RunLogError = RunLogError PatchError
  deriving (Eq, Show)

instance Exception RunLogError

-- | The state of one run log read loop.
data LogDriver = LogDriver
  { ldPending :: [RunLogPatch]
  , ldSource :: Maybe (Stream Value)
  , ldFinal :: Maybe Value
  , ldEnded :: Bool
  , ldError :: Maybe SomeException
  }

-- | Turn a call into its stream of run log patches. The call runs only when
-- the stream is read, one chunk per read: the queued patches come first, then
-- one chunk is pulled, whose callback patches are queued before the chunk's own
-- patches (the @/streamed_output/-@ add and the @/final_output@ diff). The end
-- is sticky and the call's error follows the patches produced before it.
streamRunLog
  :: RunLogOptions
  -> RunnableConfig
  -> (RunnableConfig -> IO (Stream Value))
  -- ^ The call, in streaming mode.
  -> IO (Stream RunLogPatch)
streamRunLog opts config call = do
  h <- newLogStreamHandler (LogStreamOptions (runLogFilter opts) True)
  let cfg = addConfigHandler (runLogCallbacks opts h) config
  ref <- newIORef (LogDriver [] Nothing Nothing False Nothing)
  let finish merr = do
        logStreamClose h
        rest <- logStreamDrain h
        modifyIORef' ref $ \s -> s {ldEnded = True, ldError = merr, ldPending = ldPending s ++ rest}
      chunkPatch st chunk =
        let old = ldFinal st
            added = old >>= \o -> runLogAdd opts o chunk
            new = fromMaybe chunk added
            base = maybe Nothing (const old) added
            streamedOps =
              [ LogOperation PatchAdd "/streamed_output/-" (Just chunk)
              | runLogWithStreamedOutput opts
              ]
            diffOps = [o {loPath = "/final_output" <> loPath o} | o <- diffValues base new]
         in (new, RunLogPatch (streamedOps ++ diffOps))
      pull st = do
        r <- try $ case ldSource st of
          Just s -> streamNext s
          Nothing -> do
            s <- call cfg
            modifyIORef' ref (\x -> x {ldSource = Just s})
            streamNext s
        case r of
          Left err -> finish (Just (err :: SomeException))
          Right Nothing -> finish Nothing
          Right (Just chunk) -> do
            queued <- logStreamDrain h
            let (new, patch) = chunkPatch st chunk
            modifyIORef' ref $ \s ->
              s {ldFinal = Just new, ldPending = queued ++ [patch | not (null (rlpOps patch))]}
      step = do
        st <- readIORef ref
        case ldPending st of
          (p : ps) -> writeIORef ref st {ldPending = ps} >> pure (Just p)
          []
            | ldEnded st -> case ldError st of
                Just err -> writeIORef ref st {ldError = Nothing} >> throwIO err
                Nothing -> pure Nothing
            | otherwise -> do
                queued <- logStreamDrain h
                if not (null queued)
                  then modifyIORef' ref (\s -> s {ldPending = queued}) >> step
                  else pull st >> step
  pure (Stream step)

-- | Like 'streamRunLog', but each read returns the whole log rebuilt from every
-- patch so far. A patch that does not fit raises 'RunLogError'.
streamRunLogs
  :: RunLogOptions
  -> RunnableConfig
  -> (RunnableConfig -> IO (Stream Value))
  -> IO (Stream RunLog)
streamRunLogs opts config call = do
  patches <- streamRunLog opts config call
  logRef <- newIORef (RunLog [] Null)
  pure . Stream $ do
    mp <- streamNext patches
    case mp of
      Nothing -> pure Nothing
      Just p -> do
        lg <- readIORef logRef
        case combineLog lg p of
          Left err -> throwIO (RunLogError err)
          Right lg' -> writeIORef logRef lg' >> pure (Just lg')
