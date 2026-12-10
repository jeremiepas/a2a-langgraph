module LangChain.Core.Tracers.StreamSpec (spec) where

import Test.Hspec (Spec, describe)

-- | One group per requirement of the event-stream spec; the examples are added by the later tasks.
spec :: Spec
spec = describe "LangChain.Core.Tracers.Stream" $ do
  describe "a stream is read one item at a time" $ pure ()
  describe "the streaming handler protocol" $ pure ()
  describe "the memory stream between a writer and a reader" $ pure ()
  describe "monotonic time-ordered run identifiers" $ pure ()
  describe "the record of a stream event" $ pure ()
  describe "start events and the inputs they carry" $ pure ()
  describe "stream events and the chunks they carry" $ pure ()
  describe "end events and the outputs they carry" $ pure ()
  describe "tool errors" $ pure ()
  describe "custom events" $ pure ()
  describe "the name and the parent identifiers of a run" $ pure ()
  describe "filters by name, type and tag" $ pure ()
  describe "the order of nested events" $ pure ()
  describe "the event stream driver" $ pure ()
  describe "the run log entry and the run state" $ pure ()
  describe "the JSON patch operations of the run log" $ pure ()
  describe "rebuilding the run log and its state" $ pure ()
  describe "the run log driver" $ pure ()
