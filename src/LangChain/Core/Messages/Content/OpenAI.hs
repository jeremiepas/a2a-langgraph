-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | The OpenAI content-block translator.
--
-- Translates OpenAI Chat Completions and Responses content into standard
-- blocks, and converts standard blocks back to the two request formats.
--
-- This module holds the Chat Completions translation, its chunk twin and the
-- OpenAI input conversion: a Chat Completions message follows the Python
-- @_convert_to_v1_from_chat_completions@, which appends the refusal read from
-- the additional arguments between the content blocks and the tool calls, and
-- the input conversion follows @_convert_to_v1_from_openai_input@, which
-- reads the request blocks of a message and turns an @input_audio@ item into
-- an audio block and a @file@ item into a file block. Every translation is a
-- pure function of the view, so the source content is never changed.
module LangChain.Core.Messages.Content.OpenAI
  ( openAITranslator
  , convertFromOpenAIInput
  , splitResponsesReasoning
  , reasoningSummaryIndex
  , convertFromResponses
  , convertResponsesAnnotation
  , convertFromResponsesMessage
  , convertFromV03
  , OpenAIApi (..)
  , convertToOpenAIImageBlock
  , convertToOpenAIDataBlock
  , chatCompletionsBlocks
  , responsesBlocks
  ) where

import Data.Aeson (Value (..), decodeStrict, fromJSON, object, (.=))
import Data.Aeson.Text (encodeToLazyText)
import qualified Data.Text.Lazy as TextLazy
import qualified Data.Vector as Vector
import qualified Data.ByteString as ByteString
import qualified Data.Text.Encoding as Text.Encoding
import Data.Word (Word8)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Messages.Content
  ( Annotation (..)
  , AudioContentBlock (..)
  , BlockIndex (..)
  , Citation (..)
  , ContentBlock (..)
  , ContentError (..)
  , FileContentBlock (..)
  , ImageContentBlock (..)
  , InvalidToolCallContentBlock (..)
  , NonStandardAnnotation (..)
  , NonStandardContentBlock (..)
  , ReasoningContentBlock (..)
  , RefusalContentBlock (..)
  , ServerToolCallContentBlock (..)
  , ServerToolResultContentBlock (..)
  , ServerToolStatus (..)
  , TextContentBlock (..)
  , ToolCallChunkContentBlock (..)
  , ToolCallContentBlock (..)
  , contentBlockFromValue
  )
import LangChain.Core.Messages.Content.Translate
  ( ChunkPosition (..)
  , MessageView (..)
  , Translator (..)
  , nonStandardBlock
  , toolCallArgs
  , toolCallFragment
  , toolCallId
  , toolCallIndexOf
  , toolCallName
  , viewContentBlocks
  )

-- | The translator of the OpenAI provider.
--
-- The two translations share the same list of blocks: a Chat Completions
-- chunk answers the same block kinds as its whole message, which is how the
-- Python translation reads a stream.
openAITranslator :: Translator
openAITranslator = Translator
  { translateMessage = chatCompletionsMessage
  , translateChunk = chatCompletionsChunk
  }

-- | Translate a whole Chat Completions message into its standard blocks.
--
-- A text content becomes one text block when it is not empty, a block list
-- keeps its blocks with unknown kinds wrapped as non-standard, the refusal of
-- the additional arguments becomes one refusal block, and the message tool
-- calls, valid or invalid, each become their own block. A message the
-- translator does handle always answers a list, so the caller never falls
-- back on the OpenAI provider.
chatCompletionsMessage :: MessageView -> Maybe [ContentBlock]
chatCompletionsMessage view =
  Just
    ( contentBlocks view
        <> maybe [] pure (refusalBlock view)
        <> map toolCallBlock (viewToolCalls view)
        <> map invalidToolCallBlock (viewInvalidToolCalls view)
    )

-- | Translate the content of a Chat Completions chunk.
--
-- A chunk answers the same block kinds as its whole message, except the
-- streamed tool-call fragments become tool-call chunk blocks instead of whole
-- calls.
chatCompletionsChunk :: MessageView -> Maybe [ContentBlock]
chatCompletionsChunk view =
  Just
    ( contentBlocks view
        <> maybe [] pure (refusalBlock view)
        <> map toolCallChunkBlock (viewToolCallChunks view)
        <> map invalidToolCallBlock (viewInvalidToolCalls view)
    )

-- | The content blocks of the view.
--
-- An empty text content produces no block, a non-empty text content one text
-- block, and a list content one block per item, with unknown kinds wrapped as
-- non-standard blocks, following the Python translation.
contentBlocks :: MessageView -> [ContentBlock]
contentBlocks view = case viewContent view of
  String text
    | Text.null text -> []
    | otherwise -> [plainTextBlock text]
  _ -> map contentBlockFromValue (viewContentBlocks view)

-- | Build one text block of its text, with no annotations and no extras.
plainTextBlock :: Text -> ContentBlock
plainTextBlock text =
  TextBlock
    TextContentBlock
      { textBlockText = text
      , textBlockAnnotations = []
      , textBlockId = Nothing
      , textBlockIndex = Nothing
      , textBlockExtras = Map.empty
      }

-- | The refusal block of the additional arguments, when they carry one.
--
-- An additional argument whose @refusal@ is a non-empty text becomes one
-- refusal block, as the Python translation reads it.
refusalBlock :: MessageView -> Maybe ContentBlock
refusalBlock view = case Map.lookup "refusal" (viewAdditionalKwargs view) of
  Just (String refusal)
    | not (Text.null refusal) ->
        Just
          ( RefusalBlock
              RefusalContentBlock
                { refusalBlockRefusal = refusal
                , refusalBlockId = Nothing
                , refusalBlockIndex = Nothing
                , refusalBlockExtras = Map.empty
                , refusalBlockUnknownFields = Map.empty
                }
          )
  _ -> Nothing

-- | Build one tool-call block from its Python dictionary.
toolCallBlock :: Value -> ContentBlock
toolCallBlock call =
  ToolCallBlock
    ToolCallContentBlock
      { toolCallBlockId = toolCallId call
      , toolCallBlockName = fromMaybe "" (toolCallName call)
      , toolCallBlockArgs = toolCallArgs call
      , toolCallBlockIndex = toolCallIndexOf call
      , toolCallBlockExtras = Map.empty
      , toolCallBlockUnknownFields = Map.empty
      }

-- | Build one tool-call chunk block from its Python dictionary.
toolCallChunkBlock :: Value -> ContentBlock
toolCallChunkBlock fragment =
  ToolCallChunkBlock
    ToolCallChunkContentBlock
      { toolCallChunkBlockId = toolCallId fragment
      , toolCallChunkBlockName = toolCallName fragment
      , toolCallChunkBlockArgs = toolCallFragment fragment
      , toolCallChunkBlockIndex = toolCallIndexOf fragment
      , toolCallChunkBlockExtras = Map.empty
      , toolCallChunkBlockUnknownFields = Map.empty
      }

-- | Build one invalid-tool-call block from its Python dictionary.
invalidToolCallBlock :: Value -> ContentBlock
invalidToolCallBlock call =
  InvalidToolCallBlock
    InvalidToolCallContentBlock
      { invalidToolCallBlockId = fieldText "id" call
      , invalidToolCallBlockName = fieldText "name" call
      , invalidToolCallBlockArgs = fieldText "args" call
      , invalidToolCallBlockError = fieldText "error" call
      , invalidToolCallBlockIndex = indexField call
      , invalidToolCallBlockExtras = Map.empty
      , invalidToolCallBlockUnknownFields = Map.empty
      }

-- | Convert the OpenAI input message objects to standard blocks.
--
-- Every message contributes the blocks of its @content@: a text content one
-- text block, and a list content its items, where a @text@ item becomes a
-- text block, an @image_url@ item an image block of the URL, an
-- @input_audio@ item an audio block of the @audio/<format>@ MIME type, a
-- @file@ item a file block, and any other item the standard block of its
-- @type@ when the message layer knows the kind and a non-standard wrapper
-- otherwise, following the Python input conversion.
convertFromOpenAIInput :: [Value] -> [ContentBlock]
convertFromOpenAIInput = concatMap inputMessageBlocks
  where
    inputMessageBlocks message = case fieldOf "content" message of
      Just (String text)
        | Text.null text -> []
        | otherwise -> [plainTextBlock text]
      Just (Array items) -> concatMap inputBlock (toList items)
      _ -> []

-- | Convert one OpenAI input item to its blocks.
--
-- The four OpenAI request kinds map onto the standard arms and any other item
-- keeps its type, wrapped as a non-standard block when the message layer does
-- not know the kind.
inputBlock :: Value -> [ContentBlock]
inputBlock value
  | blockTypeIs "text" value =
      case fieldText "text" value of
        Just text -> [plainTextBlock text]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "image_url" value =
      case fieldOf "image_url" value >>= fieldText "url" of
        Just url -> [imageBlock Nothing (Just url)]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "input_audio" value =
      case fieldOf "input_audio" value of
        Just audioObject ->
          case (fieldText "data" audioObject, fieldText "format" audioObject) of
            (Just dataValue, Just format) -> [audioBlock (Just dataValue) (Just ("audio/" <> format))]
            _ -> [nonStandardBlock value]
        Nothing -> [nonStandardBlock value]
  | blockTypeIs "file" value =
      case fieldOf "file" value of
        Just fileObject ->
          let fileData = fieldText "file_data" fileObject
              fileId = fieldText "file_id" fileObject
           in case (fileData, fileId, fieldText "filename" fileObject) of
                (Just dataValue, _, Just filename) ->
                  [ FileBlock
                      FileContentBlock
                        { fileBlockFileId = Nothing
                        , fileBlockMimeType = fileMimeType filename
                        , fileBlockUrl = Nothing
                        , fileBlockBase64 = Just dataValue
                        , fileBlockId = Nothing
                        , fileBlockIndex = Nothing
                        , fileBlockExtras = Map.empty
                        , fileBlockUnknownFields = Map.empty
                        }
                  ]
                (_, Just fileIdValue, _) -> [imageBlock (Just fileIdValue) Nothing]
                _ -> [nonStandardBlock value]
        Nothing -> [nonStandardBlock value]
  | otherwise = [contentBlockFromValue value]

-- | Split one Responses reasoning item into one reasoning block per summary part.
--
-- Follows the Python @_explode_reasoning@: an item with no @summary@ field
-- passes through as a block of its own; an item with an empty summary gives
-- one block without text; otherwise each summary part gives a block carrying
-- the part's @text@. The fields other than @type@, @reasoning@, @id@, @index@
-- and @summary@ go to the extras of the first block. When the item has an
-- @index@, the block index is 'reasoningSummaryIndex' of that index and the
-- position of the summary part.
splitResponsesReasoning :: Value -> [ContentBlock]
splitResponsesReasoning item = case fieldOf "summary" item of
  Nothing -> [contentBlockFromValue item]
  Just summary -> case summaryParts summary of
    [] -> [reasoningFor Nothing 0 firstExtras]
    parts ->
      [ reasoningFor (Just (partText part)) position (if position == 0 then firstExtras else Map.empty)
      | (position, part) <- zip [0 ..] parts
      ]
  where
    summaryParts (Array parts) = toList parts
    summaryParts _ = []
    partText part = fromMaybe "" (fieldText "text" part)
    firstExtras = case item of
      Object fields ->
        Map.fromList
          [ (Key.toText key, value)
          | (key, value) <- KeyMap.toList fields
          , Key.toText key `notElem` ["type", "reasoning", "id", "index", "summary"]
          ]
      _ -> Map.empty
    reasoningFor text position extras =
      ReasoningBlock
        ReasoningContentBlock
          { reasoningBlockReasoning = text
          , reasoningBlockId = fieldText "id" item
          , reasoningBlockIndex = fmap (BlockIndexText . (`reasoningSummaryIndex` position)) (indexField item)
          , reasoningBlockExtras = extras
          , reasoningBlockUnknownFields = Map.empty
          }

-- | The stable index of a reasoning block split from a Responses item.
--
-- The result is @lc_rs_@ followed by the lowercase hex of the UTF-8 bytes of
-- @"<index>_<summary index>"@, so index 1 with summary part 0 gives
-- @lc_rs_315f30@.
reasoningSummaryIndex :: BlockIndex -> Int -> Text
reasoningSummaryIndex index summaryIndex =
  "lc_rs_" <> Text.concat (map hexByte (ByteString.unpack (Text.Encoding.encodeUtf8 label)))
  where
    label = indexText <> "_" <> Text.pack (show summaryIndex)
    indexText = case index of
      BlockIndexInt n -> Text.pack (show n)
      BlockIndexText t -> t

-- | Two lowercase hexadecimal digits of a byte.
hexByte :: Word8 -> Text
hexByte byte = Text.pack [digit (fromIntegral byte `div` 16), digit (fromIntegral byte `mod` 16)]
  where
    digit :: Int -> Char
    digit n = "0123456789abcdef" !! n

-- | Convert the items of a Responses content list to standard blocks.
--
-- Follows the Python @_convert_to_v1_from_responses@ for the kinds of this
-- function: a @text@ item keeps its converted annotations and its index
-- prefixed @lc_txt_@; a @reasoning@ item is split by
-- 'splitResponsesReasoning'; an @image_generation_call@ with a result becomes
-- an image; a web search, file search, code interpreter, MCP call, MCP tool
-- listing and server tool search item becomes a server tool call and its
-- result; a block of a known kind passes through; and anything else becomes a
-- non-standard block whose index is prefixed @lc_ns_@ and lifted onto the
-- wrapper. A @function_call@ item is not read here, because it takes its
-- arguments from the message tool calls. The items are never changed.
convertFromResponses :: [Value] -> [ContentBlock]
convertFromResponses items = concatMap (responsesBlock items) items

-- | Convert the content of a Responses message, reading its tool calls.
--
-- Like 'convertFromResponses', except a @function_call@ item becomes the
-- message tool call (or invalid tool call) whose identifier is the item's
-- @call_id@, or the single streamed fragment of an isolated chunk, following
-- the Python @_convert_to_v1_from_responses@. The item identifier goes to the
-- @item_id@ extra, an item @index@ becomes @lc_tc_<index>@, and the @status@,
-- @namespace@ and @async@ fields go to the extras. An item that matches no
-- tool call produces no block.
convertFromResponsesMessage :: MessageView -> [ContentBlock]
convertFromResponsesMessage view = concatMap convert items
  where
    items = viewContentBlocks view
    convert item
      | blockTypeIs "function_call" item = functionCallBlocks view item
      | otherwise = responsesBlock items item

-- | The block of one @function_call@ item of a Responses message.
functionCallBlocks :: MessageView -> Value -> [ContentBlock]
functionCallBlocks view item = case chosen of
  Nothing -> []
  Just block -> [annotateToolBlock extras (prefixedIndex "lc_tc_" item) block]
  where
    callId = fromMaybe "" (fieldText "call_id" item)
    chosen = case viewToolCallChunks view of
      [fragment]
        | viewIsChunk view && viewChunkPosition view /= Just ChunkPositionLast ->
            Just (toolCallChunkBlock fragment)
      _
        | Text.null callId -> Nothing
        | otherwise -> case filter ((== Just callId) . toolCallId) (viewToolCalls view) of
            call : _ -> Just (toolCallBlock call)
            [] -> case filter ((== Just callId) . toolCallId) (viewInvalidToolCalls view) of
              invalid : _ -> Just (invalidToolCallBlock invalid)
              [] -> Nothing
    extras =
      Map.fromList
        ( [("item_id", ident) | Just ident <- [fieldOf "id" item]]
            <> [(key, value) | key <- ["status", "namespace", "async"], Just value <- [fieldOf key item]]
        )

-- | Add extras and an index to a tool-call kind of block.
--
-- The new extras win over the existing ones, and a missing new index keeps
-- the old one; any other kind of block is returned unchanged.
annotateToolBlock :: Map.Map Text Value -> Maybe BlockIndex -> ContentBlock -> ContentBlock
annotateToolBlock extras index block = case block of
  ToolCallBlock b ->
    ToolCallBlock b {toolCallBlockExtras = Map.union extras (toolCallBlockExtras b), toolCallBlockIndex = pick (toolCallBlockIndex b)}
  ToolCallChunkBlock b ->
    ToolCallChunkBlock b {toolCallChunkBlockExtras = Map.union extras (toolCallChunkBlockExtras b), toolCallChunkBlockIndex = pick (toolCallChunkBlockIndex b)}
  InvalidToolCallBlock b ->
    InvalidToolCallBlock b {invalidToolCallBlockExtras = Map.union extras (invalidToolCallBlockExtras b), invalidToolCallBlockIndex = pick (invalidToolCallBlockIndex b)}
  other -> other
  where
    pick old = maybe old Just index

-- | The additional-argument key that maps call identifiers to item identifiers.
functionCallIdsKey :: Text
functionCallIdsKey = "__openai_function_call_ids__"

-- | Convert a v0.3 @ChatOpenAI@ message into the Responses v1 form.
--
-- Follows the Python @_convert_from_v03_ai_message@. The argument is the
-- message identifier, which the view does not carry. A view is a v0.3 message
-- when its content is a list of objects and either its additional arguments
-- hold @reasoning@, @tool_outputs@, @refusal@ or the function-call identifier
-- map, or its identifier starts with @msg_@ and its response metadata
-- identifier with @resp_@; any other view is returned as it is. A v0.3 view
-- gets its content reassembled in the canonical order (reasoning, code
-- interpreter calls, MCP calls, image-generation calls, text, refusal,
-- function calls, computer calls, MCP tool listings and approval requests,
-- then every other block and tool output), and loses the @reasoning@,
-- @refusal@ and @tool_outputs@ additional arguments. The view given is never
-- changed.
convertFromV03 :: Maybe Text -> MessageView -> MessageView
convertFromV03 messageId view
  | not isV03 = view
  | otherwise =
      view
        { viewContent = Array (Vector.fromList newContent)
        , viewAdditionalKwargs = foldr Map.delete kwargs ["reasoning", "refusal", "tool_outputs"]
        }
  where
    kwargs = viewAdditionalKwargs view
    items = viewContentBlocks view
    msgPrefixed = maybe False ("msg_" `Text.isPrefixOf`) messageId
    isV03 = case viewContent view of
      Array _ ->
        all isObject items
          && ( any (`Map.member` kwargs) ["reasoning", "tool_outputs", "refusal", functionCallIdsKey]
                 || ( msgPrefixed
                        && case Map.lookup "id" (viewResponseMetadata view) of
                          Just (String rid) -> "resp_" `Text.isPrefixOf` rid
                          _ -> False
                    )
             )
      _ -> False
    isObject (Object _) = True
    isObject _ = False
    contentOrder =
      [ "reasoning", "code_interpreter_call", "mcp_call", "image_generation_call"
      , "text", "refusal", "function_call", "computer_call", "mcp_list_tools"
      , "mcp_approval_request"
      ] :: [Text]
    truthyKwarg key = case Map.lookup key kwargs of
      Just v | truthy v -> Just v
      _ -> Nothing
    reasoningItems = case truthyKwarg "reasoning" of
      Just (Object o)
        | KeyMap.member (Key.fromText "type") o -> [Object o]
        | otherwise -> [Object (KeyMap.insert (Key.fromText "type") (String "reasoning") o)]
      Just other -> [other]
      Nothing -> []
    refusalItems = [object ["type" .= ("refusal" :: Text), "refusal" .= r] | Just r <- [truthyKwarg "refusal"]]
    textItems = [withMessageId v | v <- items, blockTypeIs "text" v]
    withMessageId (Object o)
      | msgPrefixed, Just ident <- messageId = Object (KeyMap.insert (Key.fromText "id") (String ident) o)
    withMessageId v = v
    unknownContent = filter (not . blockTypeIs "text") items
    field key v = fromMaybe Null (fieldOf key v)
    functionIds = case Map.lookup functionCallIdsKey kwargs of
      Just (Object o) -> Just o
      _ -> Nothing
    withItemId callId functionCall = case (callId, functionIds) of
      (String c, Just ids)
        | Just ident <- KeyMap.lookup (Key.fromText c) ids
        , truthy ident
        , Object o <- functionCall ->
            Object (KeyMap.insert (Key.fromText "id") ident o)
      _ -> functionCall
    functionCalls = case viewToolCallChunks view of
      [fragment]
        | viewIsChunk view && viewChunkPosition view /= Just ChunkPositionLast ->
            [ withItemId
                (field "id" fragment)
                ( object
                    [ "type" .= ("function_call" :: Text)
                    , "name" .= field "name" fragment
                    , "arguments" .= field "args" fragment
                    , "call_id" .= field "id" fragment
                    ]
                )
            ]
      _ ->
        [ withItemId
            (field "id" call)
            ( object
                [ "type" .= ("function_call" :: Text)
                , "name" .= field "name" call
                , "arguments" .= TextLazy.toStrict (encodeToLazyText (field "args" call))
                , "call_id" .= field "id" call
                ]
            )
        | call <- viewToolCalls view
        ]
    outputs = case Map.lookup "tool_outputs" kwargs of
      Just (Array a) -> toList a
      _ -> []
    outputKey o = case fieldText "type" o of
      Just k | k `elem` contentOrder -> Just k
      _ -> Nothing
    tagged =
      [("reasoning", v) | v <- reasoningItems]
        <> [("refusal", v) | v <- refusalItems]
        <> [("text", v) | v <- textItems]
        <> [("function_call", v) | v <- functionCalls]
        <> [(k, o) | o <- outputs, Just k <- [outputKey o]]
    unknownOutputs = [o | o <- outputs, Nothing <- [outputKey o]]
    newContent =
      concat [[v | (k, v) <- tagged, k == key] | key <- contentOrder]
        <> unknownContent
        <> unknownOutputs

-- | Convert one Responses item, given all the items for the sibling lookup.
responsesBlock :: [Value] -> Value -> [ContentBlock]
responsesBlock siblings item = case fieldText "type" item of
  Just "text" -> [responsesText item]
  Just "reasoning" -> splitResponsesReasoning item
  Just "image_generation_call"
    | Just (String result) <- fieldOf "result" item
    , not (Text.null result) ->
        [responsesImage result item]
  Just "function_call" -> []
  Just "web_search_call" -> webSearch siblings item
  Just "file_search_call" -> fileSearch item
  Just "code_interpreter_call" -> codeInterpreter item
  Just "mcp_call" -> mcpCall item
  Just "mcp_list_tools" -> mcpListTools item
  Just "tool_search_call"
    | fieldText "execution" item == Just "server" -> toolSearchCall item
  Just "tool_search_output"
    | fieldText "execution" item == Just "server" -> toolSearchOutput item
  Just kind
    | kind `elem` knownBlockTypes -> [contentBlockFromValue item]
  _ -> [responsesNonStandard item]

-- | The fifteen block kinds of the Python @KNOWN_BLOCK_TYPES@.
knownBlockTypes :: [Text]
knownBlockTypes =
  [ "text", "reasoning", "refusal", "tool_call", "invalid_tool_call"
  , "tool_call_chunk", "image", "audio", "file", "text-plain", "video"
  , "server_tool_call", "server_tool_call_chunk", "server_tool_result"
  , "non_standard"
  ]

-- | Wrap an unknown item as non-standard, lifting its index with @lc_ns_@.
responsesNonStandard :: Value -> ContentBlock
responsesNonStandard item =
  NonStandardBlock
    NonStandardContentBlock
      { nonStandardBlockTyped = True
      , nonStandardBlockValue = case item of
          Object fields -> Object (KeyMap.delete (Key.fromText "index") fields)
          other -> other
      , nonStandardBlockId = Nothing
      , nonStandardBlockIndex = prefixedIndex "lc_ns_" item
      }

-- | A text item as a text block with converted annotations.
responsesText :: Value -> ContentBlock
responsesText item =
  TextBlock
    TextContentBlock
      { textBlockText = fromMaybe "" (fieldText "text" item)
      , textBlockAnnotations = case fieldOf "annotations" item of
          Just (Array annotations) -> map convertResponsesAnnotation (toList annotations)
          _ -> []
      , textBlockId = fieldText "id" item
      , textBlockIndex = prefixedIndex "lc_txt_" item
      , textBlockExtras = Map.empty
      }

-- | Convert one Responses annotation.
--
-- A @url_citation@ and a @file_citation@ become citations, the fields they do
-- not name going to the extras; any other annotation is kept whole as a
-- non-standard annotation.
convertResponsesAnnotation :: Value -> Annotation
convertResponsesAnnotation annotation = case fieldText "type" annotation of
  Just "url_citation" ->
    CitationAnnotation
      Citation
        { citationId = Nothing
        , citationUrl = fieldText "url" annotation
        , citationTitle = fieldText "title" annotation
        , citationStartIndex = intField "start_index" annotation
        , citationEndIndex = intField "end_index" annotation
        , citationCitedText = Nothing
        , citationExtras = extrasExcept ["type", "url", "title", "cited_text", "start_index", "end_index"] annotation
        }
  Just "file_citation" ->
    CitationAnnotation
      Citation
        { citationId = Nothing
        , citationUrl = Nothing
        , citationTitle = fieldText "filename" annotation
        , citationStartIndex = Nothing
        , citationEndIndex = Nothing
        , citationCitedText = Nothing
        , citationExtras = extrasExcept ["type", "title", "cited_text", "start_index", "end_index", "filename"] annotation
        }
  _ ->
    NonStandardAnnotation
      NonStandardAnnotationData
        { nonStandardAnnotationId = Nothing
        , nonStandardAnnotationValue = annotation
        }

-- | An image-generation call as an image block of its base64 result.
responsesImage :: Text -> Value -> ContentBlock
responsesImage result item =
  ImageBlock
    ImageContentBlock
      { imageBlockFileId = Nothing
      , imageBlockMimeType = case fieldText "output_format" item of
          Just format | not (Text.null format) -> Just ("image/" <> format)
          _ -> Nothing
      , imageBlockUrl = Nothing
      , imageBlockBase64 = Just result
      , imageBlockId = fieldText "id" item
      , imageBlockIndex = prefixedIndex "lc_img_" item
      , imageBlockExtras =
          Map.filterWithKey
            (\key _ -> key `elem` ["status", "background", "output_format", "quality", "revised_prompt", "size"])
            (objectMap item)
      , imageBlockUnknownFields = Map.empty
      }

-- | A web search call and, unless the list holds one already, its result.
webSearch :: [Value] -> Value -> [ContentBlock]
webSearch siblings item = call : [result | not alreadyThere]
  where
    ident = fromMaybe "" (fieldText "id" item)
    action = case fieldOf "action" item of
      Just a@(Object _) -> Just a
      _ -> Nothing
    sources = action >>= fieldOf "sources"
    args = maybe (object []) (objectValue . Map.delete "sources" . objectMap) action
    call =
      serverCall
        ident
        "web_search"
        args
        (prefixedIndex "lc_wsc_" item)
        Map.empty
        (extrasExcept ["type", "id", "action", "status", "index"] item)
    alreadyThere =
      any
        (\other -> fieldText "type" other == Just "web_search_result" && fieldText "id" other == Just ident)
        siblings
    (status, statusExtras) = statusParts (fieldText "status" item)
    result =
      serverResult
        ident
        status
        (case sources of
           Just s | truthy s -> Just (object ["sources" .= s])
           _ -> Nothing)
        (resultIndex "lc_wsr_" 1 item)
        statusExtras

-- | A file search call and its result.
fileSearch :: Value -> [ContentBlock]
fileSearch item =
  [ serverCall
      ident
      "file_search"
      (object ["queries" .= fromMaybe (Array mempty) (fieldOf "queries" item)])
      (prefixedIndex "lc_fsc_" item)
      Map.empty
      (extrasExcept ["type", "id", "queries", "results", "status", "index"] item)
  , serverResult
      ident
      status
      (truthyField "results" item)
      (resultIndex "lc_fsr_" 1 item)
      statusExtras
  ]
  where
    ident = fromMaybe "" (fieldText "id" item)
    (status, statusExtras) = statusParts (fieldText "status" item)

-- | A code interpreter call and its result.
codeInterpreter :: Value -> [ContentBlock]
codeInterpreter item =
  [ serverCall
      ident
      "code_interpreter"
      (maybe (object []) (\code -> object ["code" .= code]) (fieldOf "code" item))
      (prefixedIndex "lc_cic_" item)
      (extrasExcept ["type", "id", "outputs", "status", "code", "extras", "index"] item)
      Map.empty
  , serverResult
      ident
      status
      (fieldOf "outputs" item)
      (resultIndex "lc_cir_" 1 item)
      statusExtras
  ]
  where
    ident = fromMaybe "" (fieldText "id" item)
    (status, statusExtras) = statusParts (fieldText "status" item)

-- | An MCP call and its result.
mcpCall :: Value -> [ContentBlock]
mcpCall item =
  [ serverCall
      ident
      "remote_mcp"
      args
      (prefixedIndex "lc_mcp_" item)
      ( Map.unions
          [ argumentsExtras
          , maybe Map.empty (Map.singleton "tool_name") (fieldOf "name" item)
          , maybe Map.empty (Map.singleton "server_label") (fieldOf "server_label" item)
          , extrasExcept ["type", "id", "arguments", "name", "server_label", "output", "error", "extras", "index"] item
          ]
      )
      Map.empty
  , serverResult
      ident
      (if failed then ServerToolStatusError else ServerToolStatusSuccess)
      (truthyField "output" item)
      (resultIndex "lc_mcpr_" 1 item)
      (maybe Map.empty (Map.singleton "error") errorValue)
  ]
  where
    ident = fromMaybe "" (fieldText "id" item)
    (args, argumentsExtras) = case fieldText "arguments" item of
      Just arguments
        | not (Text.null arguments) ->
            case decodeStrict (Text.Encoding.encodeUtf8 arguments) of
              Just parsed -> (parsed, Map.empty)
              Nothing -> (object [], Map.singleton "arguments" (String arguments))
      _ -> (object [], Map.empty)
    errorValue = truthyField "error" item
    failed = isJust errorValue

-- | An MCP tool listing as a server call and its result.
mcpListTools :: Value -> [ContentBlock]
mcpListTools item =
  [ serverCall
      ident
      "mcp_list_tools"
      (object [])
      (prefixedIndex "lc_mlt_" item)
      ( Map.union
          (maybe Map.empty (Map.singleton "server_label") (fieldOf "server_label" item))
          (extrasExcept ["type", "id", "name", "server_label", "tools", "error", "extras", "index"] item)
      )
      Map.empty
  , serverResult
      ident
      (if failed then ServerToolStatusError else ServerToolStatusSuccess)
      (truthyField "tools" item)
      (resultIndex "lc_mltr_" 1 item)
      (maybe Map.empty (Map.singleton "error") errorValue)
  ]
  where
    ident = fromMaybe "" (fieldText "id" item)
    errorValue = truthyField "error" item
    failed = isJust errorValue

-- | A server-side tool search call.
toolSearchCall :: Value -> [ContentBlock]
toolSearchCall item =
  [ serverCall
      (fromMaybe "" (fieldText "id" item))
      "tool_search"
      (fromMaybe (object []) (fieldOf "arguments" item))
      (prefixedIndex "lc_tsc_" item)
      (extrasExcept ["type", "id", "arguments", "index"] item)
      Map.empty
  ]

-- | A server-side tool search output as a server tool result.
toolSearchOutput :: Value -> [ContentBlock]
toolSearchOutput item =
  [ serverResult
      (fromMaybe "" (fieldText "id" item))
      status
      (Just (object ["tools" .= fromMaybe (Array mempty) (fieldOf "tools" item)]))
      (resultIndex "lc_tso_" 0 item)
      (Map.insert "name" (String "tool_search") (extrasExcept ["type", "id", "status", "tools", "index"] item))
  ]
  where
    status = case fieldText "status" item of
      Just "failed" -> ServerToolStatusError
      _ -> ServerToolStatusSuccess

-- | Build a server tool call block.
serverCall :: Text -> Text -> Value -> Maybe BlockIndex -> Map.Map Text Value -> Map.Map Text Value -> ContentBlock
serverCall ident name args index extras unknown =
  ServerToolCallBlock (ServerToolCallContentBlock ident name args index extras unknown)

-- | Build a server tool result block.
serverResult :: Text -> ServerToolStatus -> Maybe Value -> Maybe BlockIndex -> Map.Map Text Value -> ContentBlock
serverResult ident status output index extras =
  ServerToolResultBlock
    (ServerToolResultContentBlock Nothing ident status output index extras Map.empty)

-- | The status of a server tool result and the extras it adds.
--
-- @failed@ is an error and @completed@ a success; any other status keeps its
-- text in the extras.
statusParts :: Maybe Text -> (ServerToolStatus, Map.Map Text Value)
statusParts (Just "failed") = (ServerToolStatusError, Map.empty)
statusParts (Just "completed") = (ServerToolStatusSuccess, Map.empty)
statusParts (Just other)
  | not (Text.null other) = (ServerToolStatusSuccess, Map.singleton "status" (String other))
statusParts _ = (ServerToolStatusSuccess, Map.empty)

-- | The text of the index of an item.
indexLabel :: BlockIndex -> Text
indexLabel (BlockIndexInt n) = Text.pack (show n)
indexLabel (BlockIndexText t) = t

-- | The index of an item prefixed by the given text, when it has one.
prefixedIndex :: Text -> Value -> Maybe BlockIndex
prefixedIndex prefix item = fmap (BlockIndexText . (prefix <>) . indexLabel) (indexField item)

-- | The index of a result: the integer index plus an offset, prefixed.
resultIndex :: Text -> Int -> Value -> Maybe BlockIndex
resultIndex prefix offset item = case indexField item of
  Just (BlockIndexInt n) -> Just (BlockIndexText (prefix <> Text.pack (show (n + offset))))
  _ -> Nothing

-- | Whether a JSON value is truthy in the Python sense.
truthy :: Value -> Bool
truthy Null = False
truthy (Bool b) = b
truthy (String s) = not (Text.null s)
truthy (Array a) = not (null a)
truthy (Object o) = not (KeyMap.null o)
truthy (Number n) = n /= 0

-- | A field of an item, when present and truthy.
truthyField :: Text -> Value -> Maybe Value
truthyField key item = case fieldOf key item of
  Just v | truthy v -> Just v
  _ -> Nothing

-- | The members of a JSON object as a map.
objectMap :: Value -> Map.Map Text Value
objectMap (Object fields) = Map.fromList [(Key.toText k, v) | (k, v) <- KeyMap.toList fields]
objectMap _ = Map.empty

-- | A map as a JSON object.
objectValue :: Map.Map Text Value -> Value
objectValue = Object . KeyMap.fromList . map (\(k, v) -> (Key.fromText k, v)) . Map.toList

-- | The members of an object whose key is not in the list.
extrasExcept :: [Text] -> Value -> Map.Map Text Value
extrasExcept known = Map.filterWithKey (\key _ -> key `notElem` known) . objectMap

-- | Read an integer field of a JSON object.
intField :: Text -> Value -> Maybe Int
intField key value = case fieldOf key value of
  Just number@Number {} -> case fromJSON number of
    Success n -> Just n
    Error _ -> Nothing
  _ -> Nothing

-- | Build an image block from its file identifier or its URL.
imageBlock :: Maybe Text -> Maybe Text -> ContentBlock
imageBlock fileId url =
  ImageBlock
    ImageContentBlock
      { imageBlockFileId = fileId
      , imageBlockMimeType = Nothing
      , imageBlockUrl = url
      , imageBlockBase64 = Nothing
      , imageBlockId = Nothing
      , imageBlockIndex = Nothing
      , imageBlockExtras = Map.empty
      , imageBlockUnknownFields = Map.empty
      }

-- | Build an audio block from its base64 data and its MIME type.
audioBlock :: Maybe Text -> Maybe Text -> ContentBlock
audioBlock base64 mimeType =
  AudioBlock
    AudioContentBlock
      { audioBlockFileId = Nothing
      , audioBlockMimeType = mimeType
      , audioBlockUrl = Nothing
      , audioBlockBase64 = base64
      , audioBlockId = Nothing
      , audioBlockIndex = Nothing
      , audioBlockExtras = Map.empty
      , audioBlockUnknownFields = Map.empty
      }

-- | The MIME type of a file named by its filename.
fileMimeType :: Text -> Maybe Text
fileMimeType filename
  | Text.null extension = Nothing
  | otherwise = Map.lookup extension mimeTypes
  where
    extension =
      let (before, lastDot) = Text.breakOnEnd "." (Text.toLower filename)
       in if Text.null before then "" else Text.drop 1 lastDot
    mimeTypes =
      Map.fromList
        [ ("pdf", "application/pdf")
        , ("txt", "text/plain")
        , ("md", "text/plain")
        , ("html", "text/html")
        , ("wav", "audio/wav")
        , ("mp3", "audio/mpeg")
        , ("png", "image/png")
        , ("jpg", "image/jpeg")
        , ("jpeg", "image/jpeg")
        , ("gif", "image/gif")
        ]

-- | Whether a JSON object names the given block type.
blockTypeIs :: Text -> Value -> Bool
blockTypeIs expected value = fieldText "type" value == Just expected

-- | Read a member of a JSON object, when the object carries one.
fieldOf :: Text -> Value -> Maybe Value
fieldOf key (Object fields) = KeyMap.lookup (Key.fromText key) fields
fieldOf _ _ = Nothing

-- | Read a field of a JSON object, when its value is text.
fieldText :: Text -> Value -> Maybe Text
fieldText key value = case fieldOf key value of
  Just (String text) -> Just text
  _ -> Nothing

-- | Read the index field of a JSON block object.
indexField :: Value -> Maybe BlockIndex
indexField value = case fieldOf "index" value of
  Just (String text) -> Just (BlockIndexText text)
  Just number@Number {} -> blockIndexFromNumber number
  _ -> Nothing

-- | Read an integral index from a JSON number.
blockIndexFromNumber :: Value -> Maybe BlockIndex
blockIndexFromNumber value = case fromJSON value of
  Success intValue -> Just (BlockIndexInt intValue)
  Error _ -> Nothing

-- | The OpenAI API a request block is built for.
data OpenAIApi
  = ChatCompletionsApi
  -- ^ The @chat/completions@ API.
  | ResponsesApi
  -- ^ The @responses@ API.
  deriving stock (Eq, Show)

-- | Convert a standard image block, given as JSON, to the Chat Completions
-- @image_url@ block.
--
-- A @url@ is kept as is; base64 data (standard @base64@ or v0 @data@) needs a
-- @mime_type@ and becomes a @data:<mime>;base64,<data>@ URI. Any other source
-- is refused, as the Python @convert_to_openai_image_block@ does.
convertToOpenAIImageBlock :: Value -> Either ContentError Value
convertToOpenAIImageBlock block
  | Just url <- fieldOf "url" block = Right (imageUrlBlock url)
  | isJust (fieldOf "base64" block) || fieldText "source_type" block == Just "base64" =
      case (fieldText "mime_type" block, base64Data block) of
        (Nothing, _) -> Left (ContentMissingMimeType "mime_type key is required for base64 data.")
        (Just mimeType, Just dat) ->
          Right (imageUrlBlock (String ("data:" <> mimeType <> ";base64," <> dat)))
        (Just _, Nothing) -> Left (ContentUnsupportedBlock "Block of type image has no base64 data.")
  | otherwise =
      Left (ContentUnsupportedBlock "Unsupported source type. Only 'url' and 'base64' are supported.")
  where
    imageUrlBlock url = object ["type" .= ("image_url" :: Text), "image_url" .= object ["url" .= url]]

-- | The base64 payload of a block: the v0 @data@ field, else @base64@.
base64Data :: Value -> Maybe Text
base64Data block = case fieldOf "data" block of
  Just (String dat) -> Just dat
  Just _ -> Nothing
  Nothing -> fieldText "base64" block

-- | The payload of a base64 file or audio block: v0 @data@ when the block has a
-- @source_type@, else @base64@.
sourcePayload :: Value -> Maybe Text
sourcePayload block
  | isJust (fieldOf "source_type" block) = fieldText "data" block
  | otherwise = fieldText "base64" block

-- | Convert a standard data block (image, file or audio), given as JSON, to the
-- block the given OpenAI API expects.
--
-- Old-style v0 blocks are accepted as well. A file URL is refused for Chat
-- Completions with 'ContentFileUrlUnsupported'; a block of any other kind is
-- refused with 'ContentUnsupportedBlock'. A base64 file without a filename gets
-- the placeholder @LC_AUTOGENERATED@.
convertToOpenAIDataBlock :: OpenAIApi -> Value -> Either ContentError Value
convertToOpenAIDataBlock api block = case fieldText "type" block of
  Just "image" -> do
    chat <- convertToOpenAIImageBlock block
    pure $ case api of
      ChatCompletionsApi -> chat
      ResponsesApi ->
        let imageUrl = fromMaybe Null (fieldOf "image_url" chat)
         in object
              ( [ "type" .= ("input_image" :: Text)
                , "image_url" .= fromMaybe Null (fieldOf "url" imageUrl)
                ]
                  <> [ "detail" .= detail | Just detail <- [truthyField "detail" imageUrl] ]
              )
  Just "file"
    | isBase64 -> case (fieldText "mime_type" block, sourcePayload block) of
        (Just mimeType, Just dat) ->
          let file =
                [ "file_data" .= ("data:" <> mimeType <> ";base64," <> dat)
                , "filename" .= fileName
                ]
           in Right (wrapFile file)
        (Nothing, _) -> Left (ContentMissingMimeType "mime_type key is required for base64 data.")
        (_, Nothing) -> Left (ContentUnsupportedBlock "Keys base64, url, or file_id required for file blocks.")
    | fieldText "source_type" block == Just "id" || isJust (fieldOf "file_id" block) ->
        case (if isJust (fieldOf "source_type" block) then fieldText "id" block else fieldText "file_id" block) of
          Just fileId -> Right (wrapFile ["file_id" .= fileId])
          Nothing -> Left (ContentUnsupportedBlock "Keys base64, url, or file_id required for file blocks.")
    | Just url <- fieldOf "url" block -> case api of
        ChatCompletionsApi ->
          Left (ContentFileUrlUnsupported "OpenAI Chat Completions does not support file URLs.")
        ResponsesApi -> Right (object ["type" .= ("input_file" :: Text), "file_url" .= url])
    | otherwise ->
        Left (ContentUnsupportedBlock "Keys base64, url, or file_id required for file blocks.")
  Just "audio"
    | isBase64
    , Just dat <- sourcePayload block
    , Just mimeType <- fieldText "mime_type" block ->
        Right
          ( object
              [ "type" .= ("input_audio" :: Text)
              , "input_audio" .= object ["data" .= dat, "format" .= last (Text.splitOn "/" mimeType)]
              ]
          )
    | otherwise -> Left (ContentUnsupportedBlock "Key base64 is required for audio blocks.")
  other ->
    Left (ContentUnsupportedBlock ("Block of type " <> fromMaybe "" other <> " is not supported."))
  where
    isBase64 = isJust (fieldOf "base64" block) || fieldText "source_type" block == Just "base64"
    fileName =
      fromMaybe "LC_AUTOGENERATED" $
        case truthyField "filename" block of
          Just (String name) -> Just name
          _ -> case fieldText "filename" =<< truthyField "extras" block of
            Just name -> Just name
            Nothing -> fieldText "filename" =<< truthyField "metadata" block
    wrapFile file = case api of
      ChatCompletionsApi -> object ["type" .= ("file" :: Text), "file" .= object file]
      ResponsesApi -> object (("type" .= ("input_file" :: Text)) : file)

-- | Whether a request block is a standard data block.
isDataKind :: Value -> Bool
isDataKind block = fieldText "type" block `elem` map Just ["image", "file", "audio"]

-- | Convert the content blocks of a message to Chat Completions request blocks.
--
-- Text blocks lose their annotations, reasoning and tool-call blocks are
-- dropped, data blocks are converted with 'convertToOpenAIDataBlock', and every
-- other block is kept as is. The first conversion error aborts the list.
chatCompletionsBlocks :: [Value] -> Either ContentError [Value]
chatCompletionsBlocks = fmap concat . traverse convertOne
  where
    convertOne block = case fieldText "type" block of
      Just "text" -> Right [object ["type" .= ("text" :: Text), "text" .= fromMaybe Null (fieldOf "text" block)]]
      Just kind | kind `elem` ["reasoning", "tool_call"] -> Right []
      _
        | isDataKind block -> pure <$> convertToOpenAIDataBlock ChatCompletionsApi block
        | otherwise -> Right [block]

-- | Convert the content blocks of a message to Responses request blocks.
--
-- Data blocks are converted with 'convertToOpenAIDataBlock'; every other block
-- is kept as is. The first conversion error aborts the list.
responsesBlocks :: [Value] -> Either ContentError [Value]
responsesBlocks = traverse convertOne
  where
    convertOne block
      | isDataKind block = convertToOpenAIDataBlock ResponsesApi block
      | otherwise = Right block
