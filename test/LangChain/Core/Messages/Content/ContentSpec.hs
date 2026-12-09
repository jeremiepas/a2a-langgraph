module Test.LangChain.Core.Messages.ContentSpec (ContentSpecTest) where

import Test.Hspec (spec)
import Test.Hspec.QuickCheck (quickCheck)

it "keeps an unknown provider block as non-standard" :: SpecTest
  where
    let obj = {"type": "thinking", "thinking": "hm"}
    in hspec $ do
      blocks <- contentBlocks [] obj

it "answers the data-block predicate for five data kinds and no for text or source-less image" :: SpecTest
  where
    let video = {"type": "video", "file_id": "vid_123"}
    let textplain = {"type": "text-plain", "text": "document content"}
    in hspec $ do
      isDataBlock video
      isDataBlock textplain

it "generates an lc_ UUID4 identifier for a text block" :: SpecTest
  where
    let t = "Hello"
    in hspec $ do
      blocks <- createTextBlocks [] t
      id <- head [id | id == generatedId t]
      isDataBlock (type, "text", t, id)
