{-# LANGUAGE OverloadedStrings #-}

-- Copyright (c) 2024 LangChain, Inc.
--
-- Adapted from langchain-core (https://github.com/langchain-ai/langchain,
-- commit b76f7c3), distributed under the MIT License. See the LICENSE file for
-- the MIT permission text.
--
-- | JSON patch operations of the run log.
module LangChain.Core.Tracers.Stream.Patch
  ( PatchOp (..)
  , LogOperation (..)
  , PatchError (..)
  , applyOperation
  , applyPatch
  , RunLogPatch (..)
  , RunLog (..)
  , combinePatches
  , combineLog
  , logOperationJSON
  , runLogPatchJSON
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

-- | The three operations of the run log.
data PatchOp
  = -- | Insert a value, or replace the document at the empty path.
    PatchAdd
  | -- | Replace an existing value.
    PatchReplace
  | -- | Remove an existing value.
    PatchRemove
  deriving (Eq, Show)

-- | One JSON patch operation: an operation, a JSON pointer path and, except
-- for a removal, a value.
data LogOperation = LogOperation
  { loOp :: PatchOp
  -- ^ The operation.
  , loPath :: Text
  -- ^ The JSON pointer path; the empty text is the whole document.
  , loValue :: Maybe Value
  -- ^ The value; 'Nothing' for a removal.
  }
  deriving (Eq, Show)

-- | The four reasons for which an operation is refused.
data PatchError
  = -- | The parent of the target does not exist.
    PatchParentMissing Text
  | -- | The target of a @replace@ or @remove@ does not exist.
    PatchPathMissing Text
  | -- | An array index is past the end of its array.
    PatchIndexOutOfRange Text
  | -- | The path is not a JSON pointer, or the operation lacks its value.
    PatchInvalidPath Text
  deriving (Eq, Show)

-- | Apply one operation to a document; the document is returned unchanged by
-- no path, a refusal returns a 'Left' and never a partial state.
applyOperation :: Value -> LogOperation -> Either PatchError Value
applyOperation doc (LogOperation op path mval)
  | T.null path = case (op, mval) of
      (PatchRemove, _) -> Left (PatchInvalidPath path)
      (_, Just v) -> Right v
      (_, Nothing) -> Left (PatchInvalidPath path)
  | otherwise = case T.uncons path of
      Just ('/', rest) -> go doc (map unescape (T.splitOn "/" rest))
      _ -> Left (PatchInvalidPath path)
  where
    unescape = T.replace "~0" "~" . T.replace "~1" "/"
    go :: Value -> [Text] -> Either PatchError Value
    go _ [] = Left (PatchInvalidPath path)
    go v [tok] = leaf v tok
    go (Object o) (tok : ts) = case KeyMap.lookup (Key.fromText tok) o of
      Nothing -> Left (PatchParentMissing path)
      Just c -> (\c' -> Object (KeyMap.insert (Key.fromText tok) c' o)) <$> go c ts
    go (Array a) (tok : ts) = case index tok of
      Just i | i < V.length a -> (\c' -> Array (a V.// [(i, c')])) <$> go (a V.! i) ts
      _ -> Left (PatchParentMissing path)
    go _ _ = Left (PatchParentMissing path)

    index tok
      | not (T.null tok) && T.all isDigit tok = Just (read (T.unpack tok))
      | otherwise = Nothing

    leaf (Object o) tok =
      let k = Key.fromText tok
       in case op of
            PatchAdd -> withValue (\v -> Object (KeyMap.insert k v o))
            PatchReplace
              | KeyMap.member k o -> withValue (\v -> Object (KeyMap.insert k v o))
              | otherwise -> Left (PatchPathMissing path)
            PatchRemove
              | KeyMap.member k o -> Right (Object (KeyMap.delete k o))
              | otherwise -> Left (PatchPathMissing path)
    leaf (Array a) tok
      | tok == "-" = case op of
          PatchAdd -> withValue (\v -> Array (V.snoc a v))
          _ -> Left (PatchInvalidPath path)
      | otherwise = case index tok of
          Nothing -> Left (PatchInvalidPath path)
          Just i -> case op of
            PatchAdd
              | i <= V.length a ->
                  withValue (\v -> let (l, r) = V.splitAt i a in Array (l V.++ V.cons v r))
              | otherwise -> Left (PatchIndexOutOfRange path)
            PatchReplace
              | i < V.length a -> withValue (\v -> Array (a V.// [(i, v)]))
              | otherwise -> Left (PatchIndexOutOfRange path)
            PatchRemove
              | i < V.length a ->
                  let (l, r) = V.splitAt i a in Right (Array (l V.++ V.drop 1 r))
              | otherwise -> Left (PatchIndexOutOfRange path)
    leaf _ _ = Left (PatchParentMissing path)

    withValue f = case mval of
      Just v -> Right (f v)
      Nothing -> Left (PatchInvalidPath path)

-- | Apply the operations in order; the first refusal stops the patch and the
-- input document is the only state left.
applyPatch :: Value -> [LogOperation] -> Either PatchError Value
applyPatch = foldl (\acc o -> acc >>= (`applyOperation` o)) . Right

-- | A batch of operations streamed by the run log; two patches are equal when
-- their operations are equal.
newtype RunLogPatch = RunLogPatch
  { rlpOps :: [LogOperation]
  -- ^ The operations, in order.
  }
  deriving (Eq, Show)

-- | The run log rebuilt so far: the state document and every operation that
-- produced it; two logs are equal when their states and operations are equal.
data RunLog = RunLog
  { rlOps :: [LogOperation]
  -- ^ Every operation applied so far, in order.
  , rlState :: Value
  -- ^ The state document.
  }
  deriving (Eq, Show)

-- | Combine two patches: both operation lists are applied from the empty
-- document ('Null').
combinePatches :: RunLogPatch -> RunLogPatch -> Either PatchError RunLog
combinePatches (RunLogPatch a) (RunLogPatch b) =
  RunLog ops <$> applyPatch Null ops
  where
    ops = a ++ b

-- | Add a patch to a log: the patch's operations are applied to the log's
-- state and appended to its operations. A refusal leaves the log unchanged.
combineLog :: RunLog -> RunLogPatch -> Either PatchError RunLog
combineLog (RunLog ops st) (RunLogPatch new) =
  RunLog (ops ++ new) <$> applyPatch st new

-- | The JSON form of an operation: @op@, @path@ and, except for a removal,
-- @value@.
logOperationJSON :: LogOperation -> Value
logOperationJSON (LogOperation op path mval) =
  object $
    ["op" .= opName, "path" .= path]
      ++ maybe [] (\v -> ["value" .= v]) mval
  where
    opName :: Text
    opName = case op of
      PatchAdd -> "add"
      PatchReplace -> "replace"
      PatchRemove -> "remove"

-- | The JSON form of a patch: an object whose @ops@ entry lists its operations.
runLogPatchJSON :: RunLogPatch -> Value
runLogPatchJSON (RunLogPatch ops) = object ["ops" .= map logOperationJSON ops]
