-- | The declaration of the channels of a typed state.
--
-- A Haskell record has no runtime annotation to read, so the channels of a
-- state are declared explicitly: 'Field', 'SomeField' and 'StateSpec' bind the
-- state record, the channel record and the update record with one field per
-- channel, and the operations apply a step's updates, assemble the state, and
-- turn the channel record into a checkpoint map and back.
module LangGraph.Channels.Declare () where
