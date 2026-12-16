-- | Building a checkpoint from channels and restoring channels from a
-- checkpoint.
--
-- 'emptyCheckpoint' and 'createCheckpoint' build checkpoints from live
-- channels, 'deltaChannelsToSnapshot' and the counter plan decide which delta
-- channels snapshot, 'markBumpsSeen' keeps the versions seen consistent when a
-- snapshot bumps a channel, and 'channelsFromCheckpoint' restores channels
-- from a checkpoint, replaying the delta history of the channels that need
-- it. It mirrors @langgraph/pregel/_checkpoint.py@.
module LangGraph.Channels.Checkpoint () where
