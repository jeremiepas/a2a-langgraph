-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The Groq content-block translator.
--
-- Recovers reasoning and executed tools from the additional arguments and
-- translates them with the message tool calls into standard blocks. The
-- reasoning block comes first, then one server tool call and its result per
-- executed tool, then the non-empty text content, and last the tool calls of
-- the message. A Python executed tool may carry arguments that are not valid
-- JSON because Groq leaves the quotes of its code unescaped; that code is
-- extracted from the single @code@ string, and an entry whose arguments cannot
-- be read in either way is skipped. The translation is a pure function of the
-- view, so the source content is never changed.
module LangChain.Core.Messages.Content.Groq
  ( groqTranslator
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Vector as Vector
import LangChain.Core.Messages.Content
  ( ContentBlock (..)
  , ReasoningContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallContentBlock (..)
  )
import LangChain.Core.Messages.Content.Translate
  ( MessageView (..)
  , Translator (..)
  , extractReasoningFromAdditionalKwargs
  , populateExtras
  , toolCallArgs
  , toolCallId
  , toolCallName
  )

-- | The translator of the Groq provider.
--
-- A whole message and a chunk answer the same blocks, because the Python
-- translator delegates both entry points to one conversion.
groqTranslator :: Translator
groqTranslator = Translator
  { translateMessage = groqMessage
  , translateChunk = groqMessage
  }

-- | Translate a Groq message into its standard blocks.
--
-- The blocks come in the Python order: the reasoning carried in the additional
-- arguments, the server tool calls and results of the executed tools, the
-- non-empty text content, and the tool calls of the message.
groqMessage :: MessageView -> Maybe [ContentBlock]
groqMessage view =
  Just
    ( reasoningBlocks
        <> executedToolBlocks
        <> textBlocks
        <> map toolCallBlock (viewToolCalls view)
    )
  where
    reasoningBlocks =
      case extractReasoningFromAdditionalKwargs (viewAdditionalKwargs view) of
        Just reasoning -> [reasoningBlock reasoning]
        Nothing -> []

    executedToolBlocks =
      case Map.lookup "executed_tools" (viewAdditionalKwargs view) of
        Just (Array tools) ->
          concat
            [ executedToolBlocksOf index tool
            | (index, tool) <- zip [0 ..] (Vector.toList tools)
            ]
        _ -> []

    textBlocks =
      case viewContent view of
        String text
          | not (Text.null text) -> [textBlock text]
        _ -> []

-- | Build one reasoning block from the text recovered from the additional
-- arguments.
reasoningBlock :: Text -> ContentBlock
reasoningBlock reasoning =
  ReasoningBlock
    ReasoningContentBlock
      { reasoningBlockReasoning = Just reasoning
      , reasoningBlockId = Nothing
      , reasoningBlockIndex = Nothing
      , reasoningBlockExtras = Map.empty
      , reasoningBlockUnknownFields = Map.empty
      }

-- | Build one text block from a non-empty text content.
textBlock :: Text -> ContentBlock
textBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | Build one tool-call block from its Python dictionary.
toolCallBlock :: Value -> ContentBlock
toolCallBlock call =
  ToolCallBlock
    ToolCallContentBlock
      { toolCallBlockId = toolCallId call
      , toolCallBlockName = fromMaybe "" (toolCallName call)
      , toolCallBlockArgs = toolCallArgs call
      , toolCallBlockIndex = Nothing
      , toolCallBlockExtras = Map.empty
      , toolCallBlockUnknownFields = Map.empty
      }

-- | The blocks of one executed tool.
--
-- The entry answers its server tool call and result, or nothing at all when
-- its arguments cannot be read. An entry without arguments still answers its
-- result, because the Python conversion appends the result independently of
-- the call.
executedToolBlocksOf :: Int -> Value -> [ContentBlock]
executedToolBlocksOf index tool =
  case executedArguments tool of
    ArgumentsSkipped -> []
    arguments -> callBlocks arguments <> resultBlocks
  where
    callBlocks arguments =
      case arguments of
        ArgumentsParsed args
          | isObject args -> [serverToolCallBlock index (executedToolName tool) args]
        _ -> []

    resultBlocks =
      case fieldOf "output" tool of
        Just output
          | truthy output -> [serverToolResultBlock index output tool]
        _ -> []

-- | The arguments of an executed tool, or the decision to skip its entry.
data ExecutedArguments
  = ArgumentsSkipped
  -- ^ The arguments are unreadable, so the whole entry is skipped.
  | ArgumentsAbsent
  -- ^ The entry carries no arguments, so it has no call.
  | ArgumentsParsed !Value
  -- ^ The arguments were read as a JSON value.

-- | Read the arguments of an executed tool.
--
-- The arguments are parsed as JSON; a Python entry that is not valid JSON falls
-- back to extracting the code of a single unescaped @code@ string, and a
-- @python@ function entry takes its raw arguments as the code. Every other
-- unreadable entry is skipped.
executedArguments :: Value -> ExecutedArguments
executedArguments tool =
  case fieldOf "arguments" tool of
    Just (String raw)
      | not (Text.null raw) ->
          case decodeJson raw of
            Just parsed -> ArgumentsParsed parsed
            Nothing ->
              case (fieldText "type" tool, fieldText "name" tool) of
                (Just "python", _) ->
                  maybe ArgumentsSkipped ArgumentsParsed (parseCodeJson raw)
                (Just "function", Just "python") ->
                  ArgumentsParsed (Object (KeyMap.singleton "code" (String raw)))
                _ -> ArgumentsSkipped
    _ -> ArgumentsAbsent

-- | Decode a text as a JSON value.
decodeJson :: Text -> Maybe Value
decodeJson text =
  case eitherDecodeStrict' (encodeUtf8 text) of
    Right value -> Just value
    Left _ -> Nothing

-- | Extract the Python code of a Groq executed tool.
--
-- Groq may leave the quotes inside the code unescaped, so the arguments do not
-- parse as JSON. The Python helper matches a single @code@ string and keeps
-- the whole text between its quotes, which recovers the code unchanged.
parseCodeJson :: Text -> Maybe Value
parseCodeJson raw = do
  let stripped = Text.strip raw
  inner <- Text.stripPrefix "{" stripped >>= Text.stripSuffix "}"
  afterKey <- Text.stripPrefix "\"code\"" (Text.strip inner)
  afterColon <- Text.stripPrefix ":" (Text.strip afterKey)
  afterQuote <- Text.stripPrefix "\"" (Text.strip afterColon)
  code <- Text.stripSuffix "\"" (Text.stripEnd afterQuote)
  pure (Object (KeyMap.singleton "code" (String code)))

-- | The server tool name of an executed tool.
--
-- A search runs a web search, Python and the @python@ function run the code
-- interpreter, and every other tool keeps the empty name.
executedToolName :: Value -> Text
executedToolName tool
  | fieldText "type" tool == Just "search" = "web_search"
  | fieldText "type" tool == Just "python" = "code_interpreter"
  | fieldText "type" tool == Just "function"
  , fieldText "name" tool == Just "python" =
      "code_interpreter"
  | otherwise = ""

-- | Build one server tool call from an executed tool.
serverToolCallBlock :: Int -> Text -> Value -> ContentBlock
serverToolCallBlock index name args =
  ServerToolCallBlock
    ServerToolCallContentBlock
      { serverToolCallBlockId = Text.pack (show index)
      , serverToolCallBlockName = name
      , serverToolCallBlockArgs = args
      , serverToolCallBlockIndex = Nothing
      , serverToolCallBlockExtras = Map.empty
      , serverToolCallBlockUnknownFields = Map.empty
      }

-- | Build one successful server tool result from an executed tool.
--
-- The other fields of the entry join the extras, as the Python helper
-- populates them beyond the known fields.
serverToolResultBlock :: Int -> Value -> Value -> ContentBlock
serverToolResultBlock index output tool =
  ServerToolResultBlock
    ServerToolResultContentBlock
      { serverToolResultBlockId = Nothing
      , serverToolResultBlockToolCallId = Text.pack (show index)
      , serverToolResultBlockStatus = ServerToolStatusSuccess
      , serverToolResultBlockOutput = Just output
      , serverToolResultBlockIndex = Nothing
      , serverToolResultBlockExtras =
          populateExtras ["type", "arguments", "index", "output"] tool
      , serverToolResultBlockUnknownFields = Map.empty
      }

-- | Read a member of a JSON object.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Read a text member of a JSON object.
fieldText :: Text -> Value -> Maybe Text
fieldText key value =
  case fieldOf key value of
    Just (String text) -> Just text
    _ -> Nothing

-- | Whether a JSON value is a JSON object.
isObject :: Value -> Bool
isObject (Object _) = True
isObject _ = False

-- | Whether a JSON value counts as true in Python.
truthy :: Value -> Bool
truthy Null = False
truthy (Bool value) = value
truthy (String text) = not (Text.null text)
truthy (Array items) = not (Vector.null items)
truthy (Object fields) = not (KeyMap.null fields)
truthy (Number number) = number /= 0
