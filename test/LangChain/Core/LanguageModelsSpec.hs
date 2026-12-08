module LangChain.Core.LanguageModelsSpec (spec) where

import Data.Proxy (Proxy (..))
import LangChain.Core.LanguageModels qualified as LanguageModels
import LangChain.Core.LanguageModels.ChatModels
  ( Content (..)
  , Message (..)
  , aiMessage
  )
import LangChain.Core.Outputs qualified as Outputs
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The tests of the two umbrella modules.
spec :: Spec
spec = do
  describe "LangChain.Core.LanguageModels" $ do
    it "re-exports every documented base name" $ do
      seen LanguageModels.BaseLanguageModel
      seen LanguageModels.baseCache
      seen LanguageModels.baseVerbose
      seen LanguageModels.baseTags
      seen LanguageModels.baseMetadata
      seen LanguageModels.baseTokenize
      seen LanguageModels.defaultBufferOptions
      seen LanguageModels.getTokenIds
      seen LanguageModels.getNumTokens
      seen LanguageModels.getNumTokensFromMessages

    it "re-exports every documented chat model name" $ do
      seen LanguageModels.ChatModel
      seen LanguageModels.chatModelBase
      seen LanguageModels.chatModelType
      seen LanguageModels.chatModelIdentifyingParams
      seen LanguageModels.chatModelGenerate
      seen LanguageModels.chatModelStream
      seen LanguageModels.chatModelRateLimiter
      seen LanguageModels.chatModelDisableStreaming
      seen LanguageModels.chatModelOutputVersion
      seen LanguageModels.chatModelProfile
      seen LanguageModels.chatModelSupportsTools
      seen LanguageModels.chatModelStructuredStrategies
      seen LanguageModels.chatModelStructuredCall
      seen LanguageModels.chatModelCombineOutputs
      seen (Proxy :: Proxy LanguageModels.ModelInput)
      seen LanguageModels.ModelText
      seen LanguageModels.ModelMessages
      seen LanguageModels.Runnable
      seen LanguageModels.runnableName
      seen LanguageModels.runnableInvoke
      seen LanguageModels.runnableLambda
      seen LanguageModels.invoke
      seen LanguageModels.CallOptions
      seen LanguageModels.callConfig
      seen LanguageModels.callStop
      seen LanguageModels.callParams
      seen LanguageModels.callTools
      seen LanguageModels.defaultCallOptions
      seen LanguageModels.GenerateRequest
      seen LanguageModels.generateMessages
      seen LanguageModels.generateStop
      seen LanguageModels.generateParams
      seen LanguageModels.generateTools
      seen LanguageModels.generateToolChoice
      seen LanguageModels.defaultGenerateRequest
      seen (Proxy :: Proxy LanguageModels.OutputVersion)
      seen LanguageModels.ContentProviderVersion
      seen LanguageModels.ContentStandardVersion
      seen (Proxy :: Proxy LanguageModels.StreamingSwitch)
      seen LanguageModels.StreamingAllowed
      seen LanguageModels.StreamingDisabled
      seen LanguageModels.StreamingDisabledWithTools
      seen (Proxy :: Proxy LanguageModels.ToolDefinition)
      seen LanguageModels.DefinitionTool
      seen LanguageModels.DefinitionSchema
      seen LanguageModels.DefinitionFunction
      seen (Proxy :: Proxy LanguageModels.ToolChoice)
      seen LanguageModels.ChoiceModel
      seen LanguageModels.ChoiceAny
      seen LanguageModels.ChoiceNone
      seen LanguageModels.ChoiceNamed
      seen (Proxy :: Proxy LanguageModels.StructuredStrategy)
      seen LanguageModels.StructuredToolCall
      seen LanguageModels.StructuredJsonMode
      seen LanguageModels.StructuredJsonSchema
      seen LanguageModels.StructuredOptions
      seen LanguageModels.structuredIncludeRaw
      seen LanguageModels.structuredStrategy
      seen LanguageModels.structuredName
      seen LanguageModels.structuredStrict
      seen LanguageModels.structuredExtra
      seen LanguageModels.defaultStructuredOptions
      seen (Proxy :: Proxy LanguageModels.StructuredOutput)
      seen LanguageModels.StructuredParsed
      seen LanguageModels.StructuredRaw
      seen LanguageModels.structuredRawMessage
      seen LanguageModels.structuredParsedValue
      seen LanguageModels.structuredParsingError
      seen (Proxy :: Proxy LanguageModels.ChatModelStreamError)
      seen LanguageModels.NoGenerationChunks
      seen LanguageModels.StreamChunkNotAssistant
      seen (Proxy :: Proxy LanguageModels.ChatModelCacheError)
      seen LanguageModels.AskedToCacheWithoutCache
      seen (Proxy :: Proxy LanguageModels.ChatModelError)
      seen LanguageModels.BindToolsNotImplemented
      seen LanguageModels.StructuredOutputNotImplemented
      seen LanguageModels.UnsupportedStructuredStrategy
      seen LanguageModels.defaultChatModel
      seen LanguageModels.simpleChatModel
      seen LanguageModels.newChatModel
      seen LanguageModels.outputVersionOf
      seen LanguageModels.modelInputMessages
      seen LanguageModels.invokeChatModel
      seen LanguageModels.chatModelRunnable
      seen LanguageModels.batchChatModel
      seen LanguageModels.generatePromptChatModel
      seen LanguageModels.generateChatModel
      seen LanguageModels.generateWithCache
      seen LanguageModels.cachePromptKey
      seen LanguageModels.cacheModelKey
      seen LanguageModels.shouldStream
      seen LanguageModels.streamChatModel
      seen LanguageModels.bindTools
      seen LanguageModels.requireStructuredStrategy
      seen LanguageModels.formatForTracing

    it "re-exports every documented structured, profile and fake name" $ do
      seen (Proxy :: Proxy LanguageModels.StructuredCall)
      seen (Proxy :: Proxy LanguageModels.StructuredError)
      seen LanguageModels.StructuredArgumentsNotJson
      seen LanguageModels.ModelRefusalError
      seen LanguageModels.refusalErrorMessage
      seen LanguageModels.refusalRawMessage
      seen LanguageModels.withStructuredOutput
      seen LanguageModels.resolveSchemaName
      seen LanguageModels.refusalFromMessage
      seen LanguageModels.ModelProfile
      seen LanguageModels.unModelProfile
      seen LanguageModels.modelProfileDeclaredKeys
      seen LanguageModels.modelProfileUnknownKeys
      seen LanguageModels.modelProfileWarning
      seen LanguageModels.warnModelProfile
      seen LanguageModels.profileName
      seen LanguageModels.profileStatus
      seen LanguageModels.profileReleaseDate
      seen LanguageModels.profileLastUpdated
      seen LanguageModels.profileOpenWeights
      seen LanguageModels.profileMaxInputTokens
      seen LanguageModels.profileTextInputs
      seen LanguageModels.profileImageInputs
      seen LanguageModels.profileImageUrlInputs
      seen LanguageModels.profilePdfInputs
      seen LanguageModels.profileAudioInputs
      seen LanguageModels.profileVideoInputs
      seen LanguageModels.profileImageToolMessage
      seen LanguageModels.profilePdfToolMessage
      seen LanguageModels.profileMaxOutputTokens
      seen LanguageModels.profileReasoningOutput
      seen LanguageModels.profileReasoningEffortLevels
      seen LanguageModels.profileReasoningEffortDefault
      seen LanguageModels.profileTextOutputs
      seen LanguageModels.profileImageOutputs
      seen LanguageModels.profileAudioOutputs
      seen LanguageModels.profileVideoOutputs
      seen LanguageModels.profileToolCalling
      seen LanguageModels.profileToolChoice
      seen LanguageModels.profileToolCallStreaming
      seen LanguageModels.profileMidConversationSystemMessages
      seen LanguageModels.profileMidConversationTools
      seen LanguageModels.profileStructuredOutput
      seen LanguageModels.profileAttachment
      seen LanguageModels.profileTemperature
      seen (Proxy :: Proxy LanguageModels.FakeListChatModelError)
      seen LanguageModels.FakeListModelOptions
      seen LanguageModels.fakeListSleep
      seen LanguageModels.fakeListErrorOnChunkNumber
      seen LanguageModels.defaultFakeListModelOptions
      seen (Proxy :: Proxy LanguageModels.FakeMessagesListModel)
      seen (Proxy :: Proxy LanguageModels.FakeListModel)
      seen (Proxy :: Proxy LanguageModels.FakeChatModel)
      seen (Proxy :: Proxy LanguageModels.GenericFakeChatModel)
      seen (Proxy :: Proxy LanguageModels.ParrotFakeChatModel)
      seen LanguageModels.newFakeMessagesListModel
      seen LanguageModels.newFakeListModel
      seen LanguageModels.newFakeListModelWith
      seen LanguageModels.fakeChatModel
      seen LanguageModels.genericFakeChatModel
      seen LanguageModels.parrotFakeChatModel

    it "builds and invokes a chat model through the umbrella" $ do
      let model =
            LanguageModels.simpleChatModel "umbrella-model" $ \_ ->
              pure (MessageAI (aiMessage (TextContent "hello")))
      LanguageModels.chatModelType model `shouldBe` "umbrella-model"
      message <-
        LanguageModels.invokeChatModel
          model
          (LanguageModels.ModelText "hello")
          LanguageModels.defaultCallOptions
      message `shouldBe` MessageAI (aiMessage (TextContent "hello"))

  describe "LangChain.Core.Outputs" $ do
    it "re-exports every documented result name" $ do
      seen Outputs.Generation
      seen Outputs.generationText
      seen Outputs.generationInfo
      seen Outputs.GenerationChunk
      seen Outputs.generationChunkText
      seen Outputs.generationChunkInfo
      seen Outputs.ChatGeneration
      seen Outputs.chatGenerationMessage
      seen Outputs.chatGenerationInfo
      seen Outputs.chatGenerationText
      seen Outputs.chatGeneration
      seen Outputs.ChatGenerationChunk
      seen Outputs.chatGenerationChunkMessage
      seen Outputs.chatGenerationChunkInfo
      seen Outputs.addChatGenerationChunk
      seen Outputs.mergeChatGenerationChunks
      seen Outputs.ChatResult
      seen Outputs.chatResultGenerations
      seen Outputs.chatResultOutput
      seen (Proxy :: Proxy Outputs.GenerationValue)
      seen Outputs.PlainGeneration
      seen Outputs.ChatGenerationValue
      seen Outputs.LLMResult
      seen Outputs.llmResultGenerations
      seen Outputs.llmResultOutput
      seen Outputs.llmResultRun
      seen Outputs.flattenLLMResult
      seen Outputs.RunId
      seen Outputs.unRunId
      seen Outputs.RunInfo
      seen Outputs.runInfoRunId
      seen Outputs.mergeGenerationInfo

-- | Force a name to be in scope without inspecting its value.
seen :: a -> IO ()
seen value = value `seq` pure ()
