-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from LangGraph <https://github.com/langchain-ai/langgraph>, commit 3e3dbd4.
-- Licensed under the MIT License; see LICENSE.
--
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | The declaration of the channels of a typed state.
--
-- A Haskell record has no runtime annotation to read, so the channels of a
-- state are declared explicitly: 'Field', 'SomeField' and 'StateSpec' bind the
-- state record and the update record with one field per channel, and the
-- operations apply a step's updates, assemble the state, and turn the channels
-- into a checkpoint map and back.
--
-- A field carries the channel of one state field together with the closures
-- that read and write it. The closures are built at the site of the declaration
-- ('mkField'), where the concrete channel type and its 'Channel' and
-- 'SerdeType' instances are in scope, so the operations below work over a
-- heterogeneous list of fields without naming a single channel type.
module LangGraph.Channels.Declare (
    Field,
    SomeField,
    StateSpec,
    mkStateSpec,
    mkField,
    stepChannels,
    assembleState,
    availableNames,
    consumeChans,
    finishChans,
    copyChans,
    checkpointMap,
    restoreChans
  ) where

import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import LangGraph.Channels.Base
  ( Channel
  , ChannelStored
  , ChannelUpdate
  , ChannelValue
  , channelAvailable
  , channelConsume
  , channelCopy
  , channelFinish
  , channelRead
  , channelRestore
  , channelStored
  , channelUpdate
  )
import LangGraph.Checkpoint.Serde.Base
  ( SerdeError
  , TypedValue
  , dumpsTyped
  )
import LangGraph.Checkpoint.Serde.JsonPlus ()
import LangGraph.Errors (LangGraphError (ChannelRestoreFailed))

-- | One field of a declared state: the channel of one state field and the
--   closures that read and write it.
--
-- The closures are plain functions, so the operations of this module apply them
-- without a 'Channel' or 'SerdeType' instance in scope.
data Field c s u = Field
  { -- | The name of the field, used in the checkpoint map and the restore
    --   error.
    fieldName :: Text
  , -- | The channel that holds the field.
    fieldChannel :: c
  , -- | Apply one step's updates to the channel.
    fieldUpdate :: c -> [ChannelUpdate c] -> Either LangGraphError (c, Bool)
  , -- | Read the value of the channel.
    fieldRead :: c -> Either LangGraphError (ChannelValue c)
  , -- | Restore the channel from a stored form.
    fieldRestore :: c -> Maybe (ChannelStored c) -> c
  , -- | Whether the channel is available.
    fieldAvailable :: c -> Bool
  , -- | Copy the channel.
    fieldCopy :: c -> c
  , -- | Consume the channel.
    fieldConsume :: c -> Either LangGraphError (c, Bool)
  , -- | Finish the channel.
    fieldFinish :: c -> Either LangGraphError (c, Bool)
  , -- | Encode the stored form of the channel, absent when it has none.
    fieldEncodeStored :: c -> Maybe TypedValue
  , -- | Restore the channel from a checkpoint map entry, failing with
  --   'ChannelRestoreFailed' naming the field when it cannot be decoded.
    fieldRestoreStored :: c -> TypedValue -> Either LangGraphError c
  , -- | Write the channel's value into the state record.
    fieldSet :: s -> ChannelValue c -> s
  , -- | The value of the state field when the channel is empty.
    fieldInitial :: ChannelValue c
  , -- | Extract the updates of one step for the field, 'Nothing' when the step
    --   writes nothing to it.
    fieldUpdates :: u -> Maybe [ChannelUpdate c]
  }

-- | A field of a declared state, of any channel type.
--
-- It hides the channel type so that fields with different channel types can be
-- held in one list.
data SomeField s u where
  SomeField :: Field c s u -> SomeField s u

-- | The declaration of the channels of a typed state: the initial state record
--   and the fields, each carrying its channel.
data StateSpec s u = StateSpec
  { -- | The initial state record.
    specInitial :: s
  , -- | The fields of the state, in order.
    specFields :: [SomeField s u]
  }

-- | Build a state spec from an initial state and its fields.
mkStateSpec :: s -> [SomeField s u] -> StateSpec s u
mkStateSpec = StateSpec

-- | Build a field of a declared state from a name, a channel, the setter of
--   the state field, its initial value, the extraction of the field's updates
--   from the update record, and the decoder of the field's stored form.
--
-- This is the only place the concrete channel type and its instances are
-- needed. The decoder reads the stored form of the channel from a checkpoint
-- map entry; for a delta channel it tries a delta snapshot blob first and the
-- stored form second.
mkField
  :: forall c s u
   . Channel c
  => Text
  -> c
  -> (s -> ChannelValue c -> s)
  -> ChannelValue c
  -> (u -> Maybe [ChannelUpdate c])
  -> (TypedValue -> Either SerdeError (ChannelStored c))
  -> SomeField s u
mkField name channel set initial updates decode =
  SomeField
    Field
      { fieldName = name
      , fieldChannel = channel
      , fieldUpdate = channelUpdate
      , fieldRead = channelRead
      , fieldRestore = channelRestore
      , fieldAvailable = channelAvailable
      , fieldCopy = channelCopy
      , fieldConsume = channelConsume
      , fieldFinish = channelFinish
      , fieldEncodeStored = fmap dumpsTyped . channelStored
      , fieldRestoreStored = restoreStored
      , fieldSet = set
      , fieldInitial = initial
      , fieldUpdates = updates
      }
  where
    restoreStored :: c -> TypedValue -> Either LangGraphError c
    restoreStored ch value =
      case decode value of
        Left serdeError -> Left (ChannelRestoreFailed name serdeError)
        Right stored -> Right (channelRestore ch (Just stored))

-- | Apply a channel operation that returns the new channel and a change flag
--   to every field, reporting whether any field changed.
mapChannels
  :: (forall c. Field c s u -> Either LangGraphError (c, Bool))
  -> StateSpec s u
  -> Either LangGraphError (StateSpec s u, Bool)
mapChannels op spec = do
  results <- traverse apply (specFields spec)
  pure (spec { specFields = map fst results }, any snd results)
  where
    apply (SomeField f) = do
      (channel, changed) <- op f
      pure (SomeField f { fieldChannel = channel }, changed)

-- | Apply the updates of one step to the channels of a state spec.
--
-- Each field's optional update is extracted and its channel is updated once
-- with the whole list; a field whose update is absent is left alone. Returns the
-- new spec and whether any channel changed.
stepChannels
  :: StateSpec s u -> u -> Either LangGraphError (StateSpec s u, Bool)
stepChannels spec updates =
  mapChannels
    ( \f -> case fieldUpdates f updates of
        Nothing -> Right (fieldChannel f, False)
        Just us -> fieldUpdate f (fieldChannel f) us
    )
    spec

-- | Assemble the state record from the channels of a state spec.
--
-- Each channel's value is placed in the state record; an empty channel places
-- the declared initial value.
assembleState :: StateSpec s u -> s
assembleState spec = List.foldl' place (specInitial spec) (specFields spec)
  where
    place state (SomeField f) =
      fieldSet f state (either (const (fieldInitial f)) id (fieldRead f (fieldChannel f)))

-- | The names of the available channels, in the order of the fields.
availableNames :: StateSpec s u -> [Text]
availableNames spec =
  [ fieldName f | SomeField f <- specFields spec, fieldAvailable f (fieldChannel f) ]

-- | Consume every channel, reporting whether any changed.
consumeChans
  :: StateSpec s u -> Either LangGraphError (StateSpec s u, Bool)
consumeChans = mapChannels (\f -> fieldConsume f (fieldChannel f))

-- | Finish every channel, reporting whether any changed.
finishChans
  :: StateSpec s u -> Either LangGraphError (StateSpec s u, Bool)
finishChans = mapChannels (\f -> fieldFinish f (fieldChannel f))

-- | Copy every channel; the copy shares no channel value with the original.
copyChans :: StateSpec s u -> StateSpec s u
copyChans spec = spec { specFields = map copyField (specFields spec) }
  where
    copyField (SomeField f) = SomeField f { fieldChannel = fieldCopy f (fieldChannel f) }

-- | Turn the channels into a checkpoint map.
--
-- Each field's stored form is encoded under the field name; a channel with no
-- stored form is absent from the map.
checkpointMap :: StateSpec s u -> Map Text TypedValue
checkpointMap spec =
  Map.fromList
    [ (fieldName f, value)
    | SomeField f <- specFields spec
    , Just value <- [fieldEncodeStored f (fieldChannel f)]
    ]

-- | Restore the channels from a checkpoint map.
--
-- A field present in the map is restored from its stored form, failing with
-- 'ChannelRestoreFailed' naming the field when it cannot be decoded; a field
-- absent from the map is restored from the absent form.
restoreChans
  :: StateSpec s u -> Map Text TypedValue -> Either LangGraphError (StateSpec s u)
restoreChans spec stored = do
  fields <- traverse restoreField (specFields spec)
  pure spec { specFields = fields }
  where
    restoreField (SomeField f) = do
      channel <- case Map.lookup (fieldName f) stored of
        Nothing -> Right (fieldRestore f (fieldChannel f) Nothing)
        Just value -> fieldRestoreStored f (fieldChannel f) value
      pure (SomeField f { fieldChannel = channel })
