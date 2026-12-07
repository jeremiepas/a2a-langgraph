module LangChain.Core.LanguageModels.StreamSpec (spec) where

import Data.Char (isAlphaNum)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import LangChain.Core.LanguageModels.Stream qualified as Stream
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the umbrella module of the typed chat model stream.
--
-- The first test references every documented name through the umbrella, so a
-- name that is no longer re-exported fails to compile. The other two read the
-- six source modules and check that the umbrella imports the five stream modules
-- and that the import graph stays acyclic.
spec :: Spec
spec = describe "LangChain.Core.LanguageModels.Stream" $ do
  it "re-exports every documented name of Types, Model, Finish, Bridge and Gateway" $ do
    let _typesTerms =
          Stream.MessageStart
            `seq` Stream.ContentBlockStart
            `seq` Stream.ContentBlockDelta
            `seq` Stream.ContentBlockFinish
            `seq` Stream.MessageFinish
            `seq` Stream.messageStartId
            `seq` Stream.messageStartRole
            `seq` Stream.messageStartMetadata
            `seq` Stream.messageFinishMetadata
            `seq` Stream.messageFinishUsage
            `seq` Stream.messageFinishFields
            `seq` Stream.messageFinishAdditionalKwargs
            `seq` Stream.BlockIndexInt
            `seq` Stream.BlockIndexText
            `seq` Stream.TextBlock
            `seq` Stream.NonStandardBlock
            `seq` Stream.TextContentBlock
            `seq` Stream.textBlockText
            `seq` Stream.textBlockAnnotations
            `seq` Stream.textBlockId
            `seq` Stream.textBlockIndex
            `seq` Stream.textBlockExtras
            `seq` Stream.NonStandardContentBlock
            `seq` Stream.nonStandardBlockValue
            `seq` Stream.nonStandardBlockId
            `seq` Stream.nonStandardBlockIndex
            `seq` Stream.CitationAnnotation
            `seq` Stream.NonStandardAnnotation
            `seq` Stream.Citation
            `seq` Stream.citationId
            `seq` Stream.citationUrl
            `seq` Stream.citationTitle
            `seq` Stream.citationStartIndex
            `seq` Stream.citationEndIndex
            `seq` Stream.citationCitedText
            `seq` Stream.citationExtras
            `seq` Stream.NonStandardAnnotationData
            `seq` Stream.nonStandardAnnotationId
            `seq` Stream.nonStandardAnnotationValue
            `seq` Stream.UsageMetadata
            `seq` Stream.usageInputTokens
            `seq` Stream.usageOutputTokens
            `seq` Stream.usageTotalTokens
            `seq` Stream.usageInputTokenDetails
            `seq` Stream.usageOutputTokenDetails
            `seq` Stream.TextDelta
            `seq` Stream.ReasoningDelta
            `seq` Stream.ToolCallArgsDelta
            `seq` Stream.DataDelta
            `seq` Stream.BlockSnapshotDelta
            `seq` Stream.LegacyBlockDelta
            `seq` Stream.streamEventIndex
            `seq` Stream.streamEventDelta
            `seq` ()
    let _modelTerms =
          Stream.Stream
            `seq` Stream.streamNext
            `seq` Stream.EventSource
            `seq` Stream.eventSourceNext
            `seq` Stream.eventSourceClose
            `seq` Stream.ChatModelStream
            `seq` Stream.newEventCursor
            `seq` Stream.modelStreamText
            `seq` Stream.modelStreamReasoning
            `seq` Stream.modelStreamToolCalls
            `seq` Stream.modelStreamOutput
            `seq` Stream.modelStreamGatewayMetadata
            `seq` Stream.modelStreamClose
            `seq` Stream.modelStreamFinished
            `seq` Stream.TextProjection
            `seq` Stream.textProjectionNext
            `seq` Stream.textProjectionFinal
            `seq` Stream.ToolCallProjection
            `seq` Stream.toolCallProjectionNext
            `seq` Stream.toolCallProjectionFinal
            `seq` Stream.ModelStreamClosed
            `seq` Stream.ModelStreamFinishedWithoutMessage
            `seq` Stream.ToolCallChunk
            `seq` Stream.toolCallChunkId
            `seq` Stream.toolCallChunkName
            `seq` Stream.toolCallChunkArgs
            `seq` Stream.toolCallChunkIndex
            `seq` Stream.ToolCall
            `seq` Stream.toolCallId
            `seq` Stream.toolCallName
            `seq` Stream.toolCallArgs
            `seq` Stream.toolCallType
            `seq` Stream.InvalidToolCall
            `seq` Stream.invalidToolCallType
            `seq` Stream.invalidToolCallId
            `seq` Stream.invalidToolCallName
            `seq` Stream.invalidToolCallArgs
            `seq` Stream.invalidToolCallError
            `seq` Stream.MessageBlocks
            `seq` Stream.MessageText
            `seq` Stream.Message
            `seq` Stream.messageId
            `seq` Stream.messageContent
            `seq` Stream.messageText
            `seq` Stream.messageToolCalls
            `seq` Stream.messageInvalidToolCalls
            `seq` Stream.messageResponseMetadata
            `seq` Stream.messageUsageMetadata
            `seq` Stream.messageAdditionalKwargs
            `seq` Stream.BlockSlot
            `seq` Stream.slotStart
            `seq` Stream.slotText
            `seq` Stream.slotReasoning
            `seq` Stream.slotArgs
            `seq` Stream.slotData
            `seq` Stream.slotSnapshot
            `seq` Stream.slotLegacy
            `seq` Stream.slotFinished
            `seq` Stream.accumulateBlocks
            `seq` Stream.newChatModelStream
            `seq` Stream.closeModelStream
            `seq` ()
    let _finishTerms =
          Stream.FinishFields
            `seq` Stream.finishReason
            `seq` Stream.finishNormalizedReason
            `seq` Stream.finishState
            `seq` Stream.finishFields
            `seq` Stream.stop
            `seq` Stream.length
            `seq` Stream.tool_call
            `seq` Stream.refusal
            `seq` Stream.other
            `seq` ()
    let _bridgeTerms =
          Stream.MessageChunk
            `seq` Stream.messageChunkContent
            `seq` Stream.messageChunkId
            `seq` Stream.messageChunkResponseMetadata
            `seq` Stream.messageChunkUsageMetadata
            `seq` Stream.messageChunkAdditionalKwargs
            `seq` Stream.BridgedEvents
            `seq` Stream.bridgedStream
            `seq` Stream.bridgedGatewayMetadata
            `seq` Stream.startSkeleton
            `seq` Stream.finalizeBlock
            `seq` Stream.chunksToEvents
            `seq` Stream.chunksToEventList
            `seq` Stream.chunksToMessage
            `seq` Stream.messageToEvents
            `seq` ()
    let _gatewayTerms =
          Stream.GatewayOptions
            `seq` Stream.gatewayProviderPath
            `seq` Stream.gatewayBaseUrlEnv
            `seq` Stream.gatewayApiKeyEnv
            `seq` Stream.gatewayExplicitBaseUrl
            `seq` Stream.gatewayExplicitApiKey
            `seq` Stream.gatewayDefaultBaseUrl
            `seq` Stream.GatewayConfig
            `seq` Stream.gatewayBaseUrl
            `seq` Stream.gatewayApiKey
            `seq` Stream.gatewayBaseUrlFromGateway
            `seq` Stream.gatewayHeaders
            `seq` Stream.GatewayOverride
            `seq` Stream.gatewayOverrideBaseUrl
            `seq` Stream.gatewayOverrideApiKey
            `seq` Stream.gatewayOverrideHeaders
            `seq` Stream.GatewayContext
            `seq` Stream.gatewayContextOverride
            `seq` Stream.mkGatewayOverride
            `seq` Stream.withGatewayOverride
            `seq` Stream.resolveGatewayConfig
            `seq` Stream.gatewayEnvironment
            `seq` Stream.sameOrigin
            `seq` Stream.gatewayMetadataHeader
            `seq` Stream.gatewayMetadataResponseKey
            `seq` Stream.applyGatewayHeaders
            `seq` Stream.parseGatewayMetadata
            `seq` Stream.gatewayRunMetadata
            `seq` Stream.stripGatewayMetadata
            `seq` ()
    let _typeWitnesses =
          ( Proxy :: Proxy Stream.StreamEvent
          , Proxy :: Proxy Stream.BlockIndex
          , Proxy :: Proxy Stream.ContentBlock
          , Proxy :: Proxy Stream.TextContentBlock
          , Proxy :: Proxy Stream.NonStandardContentBlock
          , Proxy :: Proxy Stream.Annotation
          , Proxy :: Proxy Stream.Citation
          , Proxy :: Proxy Stream.NonStandardAnnotation
          , Proxy :: Proxy Stream.UsageMetadata
          , Proxy :: Proxy Stream.Delta
          )
    let _modelTypeWitnesses =
          ( Proxy :: Proxy (Stream.Stream ())
          , Proxy :: Proxy Stream.EventSource
          , Proxy :: Proxy Stream.ChatModelStream
          , Proxy :: Proxy Stream.TextProjection
          , Proxy :: Proxy Stream.ToolCallProjection
          , Proxy :: Proxy Stream.ModelStreamError
          , Proxy :: Proxy Stream.ToolCallChunk
          , Proxy :: Proxy Stream.ToolCall
          , Proxy :: Proxy Stream.InvalidToolCall
          , Proxy :: Proxy Stream.MessageContent
          , Proxy :: Proxy Stream.Message
          , Proxy :: Proxy Stream.BlockSlot
          )
    let _remainingTypeWitnesses =
          ( Proxy :: Proxy Stream.FinishFields
          , Proxy :: Proxy Stream.MessageChunk
          , Proxy :: Proxy Stream.BridgedEvents
          , Proxy :: Proxy Stream.GatewayOptions
          , Proxy :: Proxy Stream.GatewayConfig
          , Proxy :: Proxy Stream.GatewayOverride
          , Proxy :: Proxy Stream.GatewayContext
          )
    True `shouldBe` True

  it "lists the five stream modules in the umbrella and no other import" $ do
    umbrella <- readSourceModule umbrellaSourcePath
    Set.fromList (sourceImports umbrella)
      `shouldBe` Set.fromList (map fst (drop 1 streamModuleSources))

  it "keeps the import graph of the six stream modules acyclic" $ do
    modules <- mapM (readSourceModule . snd) streamModuleSources
    map sourceName modules `shouldBe` map fst streamModuleSources
    let graph =
          [ (module_, sourceName module_, internalImports module_)
          | module_ <- modules
          ]
        cycles =
          [ map sourceName nodes
          | CyclicSCC nodes <- stronglyConnComp graph
          ]
    cycles `shouldBe` []

-- | A source module of the stream cluster and its imports.
data SourceModule = SourceModule
  { sourceName :: String
  -- ^ The name the module declares.
  , sourceImports :: [String]
  -- ^ Every module it imports.
  }

-- | The umbrella module and the five modules it re-exports, with their paths.
streamModuleSources :: [(String, FilePath)]
streamModuleSources =
  [ (umbrellaModuleName, umbrellaSourcePath)
  , ("LangChain.Core.LanguageModels.Stream.Types", typesSourcePath)
  , ("LangChain.Core.LanguageModels.Stream.Model", modelSourcePath)
  , ("LangChain.Core.LanguageModels.Stream.Finish", finishSourcePath)
  , ("LangChain.Core.LanguageModels.Stream.Bridge", bridgeSourcePath)
  , ("LangChain.Core.LanguageModels.Stream.Gateway", gatewaySourcePath)
  ]

-- | The name of the umbrella module.
umbrellaModuleName :: String
umbrellaModuleName = "LangChain.Core.LanguageModels.Stream"

-- | The path of the umbrella module.
umbrellaSourcePath :: FilePath
umbrellaSourcePath = "src/LangChain/Core/LanguageModels/Stream.hs"

-- | The path of the event and delta module.
typesSourcePath :: FilePath
typesSourcePath = "src/LangChain/Core/LanguageModels/Stream/Types.hs"

-- | The path of the stream and projection module.
modelSourcePath :: FilePath
modelSourcePath = "src/LangChain/Core/LanguageModels/Stream/Model.hs"

-- | The path of the finish fields module.
finishSourcePath :: FilePath
finishSourcePath = "src/LangChain/Core/LanguageModels/Stream/Finish.hs"

-- | The path of the compatibility bridge module.
bridgeSourcePath :: FilePath
bridgeSourcePath = "src/LangChain/Core/LanguageModels/Stream/Bridge.hs"

-- | The path of the gateway module.
gatewaySourcePath :: FilePath
gatewaySourcePath = "src/LangChain/Core/LanguageModels/Stream/Gateway.hs"

-- | Read a module and keep only the imports of the stream cluster.
readSourceModule :: FilePath -> IO SourceModule
readSourceModule path = do
  sourceLines <- lines <$> readFile path
  let declaredName =
        case mapMaybe moduleNameOf sourceLines of
          (name : _) -> name
          [] -> path
  pure
    SourceModule
      { sourceName = declaredName
      , sourceImports = mapMaybe importNameOf sourceLines
      }

-- | The stream cluster modules a source module imports.
internalImports :: SourceModule -> [String]
internalImports module_ =
  [ imported
  | imported <- sourceImports module_
  , imported `elem` map fst streamModuleSources
  ]

-- | The name a module line declares.
moduleNameOf :: String -> Maybe String
moduleNameOf line = do
  rest <- stripPrefix "module " line
  pure (takeWhile isModuleChar rest)

-- | The module an import line names.
importNameOf :: String -> Maybe String
importNameOf line = do
  rest <- stripPrefix "import " line
  let unqualified = case stripPrefix "qualified " rest of
        Just qualifiedRest -> qualifiedRest
        Nothing -> rest
  pure (takeWhile isModuleChar unqualified)

-- | Whether a character can occur in a module name.
isModuleChar :: Char -> Bool
isModuleChar character =
  isAlphaNum character || character `elem` ("._'" :: String)
