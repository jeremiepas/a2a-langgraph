-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The OpenTelemetry tracer.
--
-- It reports the runs it observes as OpenTelemetry spans. The exporter writes to
-- a 'SpanSink' (one operation to start a span, one to end it) rather than to a
-- network client. A run becomes one span: the exporter starts it when the run
-- starts and ends it, with the end time, the status and the final attributes,
-- when the run ends or fails. The OpenTelemetry SDK and the LangSmith client are
-- not part of the library; the caller connects the sink to the backend.
module LangChain.Core.Tracers.OpenTelemetry
  ( SpanKind (..)
  , SpanStatus (..)
  , Attribute (..)
  , AttributeValue (..)
  , Span (..)
  , SpanSink (..)
  , otelExporter
  , otelSpan
  , otelAttributes
  ) where

import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Scientific (toBoundedInteger)
import Data.Text.Lazy qualified as LazyText
import Data.Vector qualified as Vector
import Data.Time.Clock (UTCTime)
import LangChain.Core.Callbacks.Base (RunId (..))
import LangChain.Core.Tracers.Exporter (Exporter (..))
import LangChain.Core.Tracers.Schemas
  ( Run (..)
  , RunType (..)
  , runMetadata
  , runTypeToken
  )

-- | The kind of a span.
data SpanKind
  = -- | A call to a model.
    SpanKindClient
  | -- | A step internal to the traced program.
    SpanKindInternal
  deriving stock (Eq, Show)

-- | The status of a span.
data SpanStatus
  = -- | The run has not ended yet.
    StatusUnset
  | -- | The run ended without an error.
    StatusOk
  | -- | The run failed, with its error text.
    StatusError !Text
  deriving stock (Eq, Show)

-- | The value of a span attribute.
data AttributeValue
  = -- | A text value.
    AttributeText !Text
  | -- | An integer value.
    AttributeInt !Int
  | -- | A list of text values.
    AttributeTexts ![Text]
  deriving stock (Eq, Show)

-- | A span attribute: a key and its value.
data Attribute = Attribute
  { attributeKey :: !Text
  -- ^ The key of the attribute.
  , attributeValue :: !AttributeValue
  -- ^ The value of the attribute.
  }
  deriving stock (Eq, Show)

-- | One OpenTelemetry span.
data Span = Span
  { spanName :: !Text
  -- ^ The name of the span, the name of the run.
  , spanKind :: !SpanKind
  -- ^ The kind of the span.
  , spanTraceId :: !Text
  -- ^ The 32 hexadecimal digits of the trace identifier of the run.
  , spanId :: !Text
  -- ^ The first 16 hexadecimal digits of the identifier of the run.
  , spanParentId :: !(Maybe Text)
  -- ^ The span identifier of the parent run, when there is one.
  , spanStartTime :: !UTCTime
  -- ^ The start time of the run.
  , spanEndTime :: !(Maybe UTCTime)
  -- ^ The end time of the run, when it has ended.
  , spanStatus :: !SpanStatus
  -- ^ The status of the span.
  , spanAttributes :: ![Attribute]
  -- ^ The attributes of the span.
  }
  deriving stock (Eq, Show)

-- | Where the exporter writes its spans.
data SpanSink = SpanSink
  { spanSinkStart :: Span -> IO ()
  -- ^ Start a span; the span has no end time.
  , spanSinkEnd :: Span -> IO ()
  -- ^ End a span, with its end time, status and final attributes.
  }

-- | An exporter that writes each run as one span to the sink.
--
-- Create starts the span and update ends it; flush does nothing.
otelExporter :: SpanSink -> Exporter
otelExporter sink =
  Exporter
    { exporterCreate = spanSinkStart sink . otelSpan
    , exporterUpdate = spanSinkEnd sink . otelSpan
    , exporterFlush = pure ()
    }

-- | The span of a run.
--
-- The status is 'StatusError' when the run has an error, 'StatusOk' when it
-- ended without one and 'StatusUnset' otherwise.
otelSpan :: Run -> Span
otelSpan run =
  Span
    { spanName = runName run
    , spanKind = kind
    , spanTraceId = hexDigits 32 (runTraceId run)
    , spanId = hexDigits 16 (runId run)
    , spanParentId = hexDigits 16 <$> runParentId run
    , spanStartTime = runStartTime run
    , spanEndTime = runEndTime run
    , spanStatus = status
    , spanAttributes = otelAttributes run
    }
  where
    kind = case runType run of
      RunTypeLlm -> SpanKindClient
      RunTypeChatModel -> SpanKindClient
      _ -> SpanKindInternal
    status = case (runError run, runEndTime run) of
      (Just err, _) -> StatusError err
      (Nothing, Just _) -> StatusOk
      (Nothing, Nothing) -> StatusUnset

-- | The leading hexadecimal digits of an identifier: the dashes are dropped and
-- the result is cut, or padded with zeros, to the given length.
hexDigits :: Int -> RunId -> Text
hexDigits n (RunId identifier) =
  Text.justifyLeft n '0' (Text.take n (Text.filter (/= '-') identifier))

-- | The JSON text of a value, compact.
jsonText :: Value -> Text
jsonText = LazyText.toStrict . encodeToLazyText

-- | The attributes of the span of a run: the common @langchain.*@ attributes
-- and the @gen_ai.*@ attributes of its kind.
otelAttributes :: Run -> [Attribute]
otelAttributes run =
  [ text "langchain.run.id" (unRunId (runId run))
  , text "langchain.run.name" (runName run)
  , text "langchain.run.type" (runTypeToken (runType run))
  , text "langchain.trace.id" (unRunId (runTraceId run))
  , text "langchain.run.inputs" (jsonText (runInputs run))
  , text "langchain.metadata" (jsonText (toJSON (runMetadata run)))
  , Attribute "langchain.tags" (AttributeTexts (runTags run))
  ]
    <> [text "langchain.parent_run.id" (unRunId parent) | parent <- maybeToList (runParentId run)]
    <> [text "langchain.run.outputs" (jsonText out) | out <- maybeToList (runOutputs run)]
    <> [text "langchain.run.error" err | err <- maybeToList (runError run)]
    <> kindAttributes
  where
    text key value = Attribute key (AttributeText value)
    kindAttributes = case runType run of
      RunTypeLlm -> text "gen_ai.operation.name" "text_completion" : requestModel <> usageAttributes
      RunTypeChatModel -> text "gen_ai.operation.name" "chat" : requestModel <> usageAttributes
      RunTypeTool ->
        [ text "gen_ai.operation.name" "execute_tool"
        , text "gen_ai.tool.name" (runName run)
        ]
      RunTypeRetriever -> [text "gen_ai.operation.name" "retrieval"]
      _ -> []
    requestModel =
      [ text "gen_ai.request.model" model
      | model <- maybeToList (serializedModel <> metadataModel)
      ]
    serializedModel = runSerialized run >>= textField "model_name"
    metadataModel = Map.lookup "ls_model_name" (runMetadata run) >>= asText
    textField key (Object object) = KeyMap.lookup (fromText key) object >>= asText
    textField _ _ = Nothing
    asText (String t) = Just t
    asText _ = Nothing
    -- The @kwargs@ of the first generation's message, in the serialized outputs.
    firstKwargs = do
      Object outputs <- runOutputs run
      Array batches <- KeyMap.lookup "generations" outputs
      Array generations <- batches Vector.!? 0
      Object generation <- generations Vector.!? 0
      Object message <- KeyMap.lookup "message" generation
      Object kwargs <- KeyMap.lookup "kwargs" message
      pure kwargs
    usage = do
      kwargs <- firstKwargs
      Object counts <- KeyMap.lookup "usage_metadata" kwargs
      pure counts
    usageAttributes =
      [ Attribute key (AttributeInt n)
      | counts <- maybeToList usage
      , (key, field) <-
          [ ("gen_ai.usage.input_tokens", "input_tokens")
          , ("gen_ai.usage.output_tokens", "output_tokens")
          , ("gen_ai.usage.total_tokens", "total_tokens")
          ]
      , Number number <- maybeToList (KeyMap.lookup field counts)
      , Just n <- [toBoundedInteger number]
      ]
        <> [ text "gen_ai.response.model" model
           | kwargs <- maybeToList firstKwargs
           , Object metadata <- maybeToList (KeyMap.lookup "response_metadata" kwargs)
           , String model <- maybeToList (KeyMap.lookup "model_name" metadata)
           ]
