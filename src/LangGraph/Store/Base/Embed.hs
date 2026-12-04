-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--

-- | The embedding function wrapper, path tokenizing and text extraction at an
-- index path.
module LangGraph.Store.Base.Embed
  ( EmbeddingFunction
  , ensureEmbeddings
  , extractTexts
  , cosineSimilarity
  , encodeVector32
  , decodeVector32
  , PathToken (..)
  , tokenizePath
  , getTextAtPath
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as ByteString
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import Data.Word (Word32, Word8)
import qualified GHC.Float as Float
import LangGraph.Store.Base (StoreError (..))
import Text.Read (readMaybe)

-- | The embedding function a store uses: it turns a list of texts into one
-- vector per text, in the same order.
type EmbeddingFunction = [Text] -> IO [[Double]]

-- | Run an embedding function over the texts of one item and check its arity.
--
-- The function is called exactly once with the given texts. It succeeds when
-- it returns one vector per text, and fails with a 'StoreEmbeddingError' when
-- the number of vectors differs, as the Python @ensure_embeddings@ does.
ensureEmbeddings :: EmbeddingFunction -> [Text] -> IO (Either StoreError [[Double]])
ensureEmbeddings embed texts = do
  vectors <- embed texts
  pure $
    if length vectors == length texts
      then Right vectors
      else
        Left
          ( StoreEmbeddingError
              ( "embedding function returned "
                  <> Text.pack (show (length vectors))
                  <> " vectors for "
                  <> Text.pack (show (length texts))
                  <> " texts"
              )
          )

-- | The cosine similarity of two vectors, a number in the closed interval
-- @[-1, 1]@.
--
-- A vector compared with itself scores @1@ and opposite vectors score @-1@. A
-- zero vector scores @0@ because it has no direction, and two vectors of
-- different lengths score @0@ because they cannot be compared.
cosineSimilarity :: [Double] -> [Double] -> Double
cosineSimilarity left right
  | length left /= length right = 0
  | leftNorm == 0 || rightNorm == 0 = 0
  | left == right = 1
  | otherwise = max (-1) (min 1 (dotProduct / (leftNorm * rightNorm)))
  where
    dotProduct = sum (zipWith (*) left right)
    leftNorm = sqrt (sum (map (\component -> component * component) left))
    rightNorm = sqrt (sum (map (\component -> component * component) right))

-- | Encode a vector as the little-endian sequence of 32-bit floats a
-- @store_vectors.embedding@ column holds.
--
-- Every component is rounded to single precision first, so a vector of @n@
-- components always takes exactly @4 * n@ bytes. The SQLite store reads the
-- bytes back with 'decodeVector32'.
encodeVector32 :: [Double] -> ByteString
encodeVector32 = ByteString.pack . concatMap encodeComponent
  where
    encodeComponent component =
      let word = Float.castFloatToWord32 (realToFrac component) :: Word32
       in [ fromIntegral (word `shiftR` shift) :: Word8
          | shift <- [0, 8, 16, 24]
          ]

-- | Decode a little-endian sequence of 32-bit floats into a vector.
--
-- The sequence is read in groups of four bytes. A trailing group that is too
-- short to hold a float is ignored, so a malformed blob never crashes a read.
decodeVector32 :: ByteString -> [Double]
decodeVector32 = go . ByteString.unpack
  where
    go (first : second : third : fourth : rest) =
      decodeWord first second third fourth : go rest
    go _ = []

-- | Decode one little-endian 32-bit float from its four bytes.
decodeWord :: Word8 -> Word8 -> Word8 -> Word8 -> Double
decodeWord first second third fourth =
  realToFrac (Float.castWord32ToFloat word)
  where
    word =
      (fromIntegral first :: Word32)
        .|. (fromIntegral second `shiftL` 8)
        .|. (fromIntegral third `shiftL` 16)
        .|. (fromIntegral fourth `shiftL` 24)

-- | One token of an index path, the unit 'tokenizePath' splits a path into.
data PathToken
  = -- | A field name inside an object, for a period-separated part of the path.
    PathField !Text
  | -- | An array index, including a negative index that counts from the end.
    PathIndex !Int
  | -- | The @[*]@ form, which matches every element of an array.
    PathArrayWildcard
  | -- | The @*@ form, which matches every field of an object.
    PathWildcard
  | -- | The @{a,b}@ form, a selection of several field paths.
    PathFields ![Text]
  deriving stock (Eq, Show)

-- | Split an index path into its tokens.
--
-- The path is split on periods, so @info.metadata.*@ becomes three tokens. An
-- array form @[n]@ or @[-1]@ becomes 'PathIndex', @[*]@ becomes
-- 'PathArrayWildcard' and @{a,b}@ becomes 'PathFields'. A standalone @*@
-- becomes 'PathWildcard'. The empty path and @$@ both address the whole value
-- and give no tokens.
--
-- A missing closing bracket or brace, an empty array index, a non-numeric array
-- index and an empty multi-field selection are malformed and give a
-- 'StoreEmbeddingError'. Text extraction turns such an error into no text, as
-- the Python @get_text_at_path@ does for an invalid index.
tokenizePath :: Text -> Either StoreError [PathToken]
tokenizePath path
  | Text.null path || path == "$" = Right []
  | otherwise = go (Text.unpack path) [] ""
  where
    go :: String -> [PathToken] -> String -> Either StoreError [PathToken]
    go [] tokens current = Right (reverse (finishField current tokens))
    go (character : rest) tokens current = case character of
      '.' -> go rest (finishField current tokens) ""
      '[' ->
        let tokens' = finishField current tokens
         in case break (== ']') rest of
              (contents, ']' : after) -> do
                token <- bracketToken contents
                go after (token : tokens') ""
              _ -> invalidPath ("missing closing bracket in " <> path)
      '{' ->
        let tokens' = finishField current tokens
         in case break (== '}') rest of
              (contents, '}' : after) -> do
                token <- multiFieldToken contents
                go after (token : tokens') ""
              _ -> invalidPath ("missing closing brace in " <> path)
      _ -> go rest tokens (character : current)

    -- Finish the field being accumulated, if it is non-empty. A field that is
    -- exactly a star is the wildcard, not a literal field name.
    finishField :: String -> [PathToken] -> [PathToken]
    finishField current tokens =
      case reverse current of
        "" -> tokens
        field
          | field == "*" -> PathWildcard : tokens
          | otherwise -> PathField (Text.pack field) : tokens

    bracketToken :: String -> Either StoreError PathToken
    bracketToken contents =
      let index = Text.strip (Text.pack contents)
       in if index == "*"
            then Right PathArrayWildcard
            else case readMaybe (Text.unpack index) of
              Just number -> Right (PathIndex number)
              Nothing -> invalidPath ("invalid array index " <> index <> " in " <> path)

    multiFieldToken :: String -> Either StoreError PathToken
    multiFieldToken contents =
      let fields =
            filter (not . Text.null) (map Text.strip (Text.splitOn "," (Text.pack contents)))
       in if null fields
            then invalidPath ("empty multi-field selection in " <> path)
            else Right (PathFields fields)

    invalidPath :: Text -> Either StoreError a
    invalidPath message = Left (StoreEmbeddingError ("invalid index path: " <> message))

-- | Extract the texts that an index path selects from a JSON value.
--
-- The path is tokenized with 'tokenizePath'. A string, a number or a boolean
-- contributes its text form, a list or an object contributes compact JSON with
-- its keys sorted, and a null, a missing field or an invalid index contributes
-- nothing. An empty path and @$@ both address the whole value and return it as
-- one JSON text. A malformed path gives no text.
getTextAtPath :: Value -> Text -> [Text]
getTextAtPath value path
  | Text.null path || path == "$" = [encodeJson value]
  | otherwise =
      case tokenizePath path of
        Left _ -> []
        Right tokens -> mapMaybe stringifyValue (extract value tokens)
  where
    extract :: Value -> [PathToken] -> [Value]
    extract current tokens = case tokens of
      [] -> [current]
      token : rest -> case token of
        PathField field -> case current of
          Object fields ->
            maybe [] (\nested -> extract nested rest) (KeyMap.lookup (Key.fromText field) fields)
          _ -> []
        PathIndex index -> case current of
          Array values ->
            let items = toList values
                position = if index < 0 then length items + index else index
             in if position < 0 || position >= length items
                  then []
                  else extract (items !! position) rest
          _ -> []
        PathArrayWildcard -> case current of
          Array values -> concatMap (\item -> extract item rest) (toList values)
          _ -> []
        PathWildcard -> case current of
          Object fields ->
            concatMap
              (\(_, nested) -> extract nested rest)
              (sortOn (Key.toText . fst) (KeyMap.toList fields))
          _ -> []
        PathFields fields -> concatMap (extractField current rest) fields

    -- A multi-field selection applies each field path at the current value and
    -- then continues with the rest of the outer path.
    extractField :: Value -> [PathToken] -> Text -> [Value]
    extractField current rest field =
      case tokenizePath field of
        Left _ -> []
        Right fieldTokens -> extract current (fieldTokens <> rest)

-- | Extract the texts that the fields of an index select from a value.
--
-- One text is returned per match of each field, in field order, so the function
-- gives the embedding function one text per vector it must return. An empty
-- field list selects no text and the field @$@ selects the whole value, exactly
-- as the Python @_extract_texts@ helper does.
extractTexts :: [Text] -> Value -> [Text]
extractTexts fields value = concatMap (getTextAtPath value) fields

-- | Turn one selected value into its text form, or nothing when it is null.
stringifyValue :: Value -> Maybe Text
stringifyValue value = case value of
  Null -> Nothing
  String text -> Just text
  Bool True -> Just "True"
  Bool False -> Just "False"
  Number number -> Just (encodeNumberValue (Number number))
  Array _ -> Just (encodeJson value)
  Object _ -> Just (encodeJson value)

-- | Encode a value as compact JSON with the keys of every object sorted.
encodeJson :: Value -> Text
encodeJson value = case value of
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  Number number -> encodeNumberValue (Number number)
  String text -> encodeString text
  Array values -> "[" <> Text.intercalate "," (map encodeJson (toList values)) <> "]"
  Object fields ->
    "{"
      <> Text.intercalate
        ","
        [ encodeString (Key.toText key) <> ":" <> encodeJson nested
        | (key, nested) <- sortOn (Key.toText . fst) (KeyMap.toList fields)
        ]
      <> "}"

-- | Encode a text as a JSON string, with the quoting and escaping of JSON.
encodeString :: Text -> Text
encodeString = encodeScalar . String

-- | Encode a numeric value in its shortest decimal form.
--
-- Aeson renders an integral number with a trailing @.0@ in some cases; the
-- text form drops it, so a JSON @25@ gives @\"25\"@ as the Python source does.
encodeNumberValue :: Value -> Text
encodeNumberValue value =
  let encoded = encodeScalar value
   in maybe encoded id (Text.stripSuffix ".0" encoded)

-- | The scalar values Aeson can encode without any object key.
encodeScalar :: Value -> Text
encodeScalar = Text.Encoding.decodeUtf8 . LazyByteString.toStrict . Aeson.encode
