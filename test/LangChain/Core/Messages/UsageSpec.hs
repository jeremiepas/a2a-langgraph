module LangChain.Core.Messages.UsageSpec (spec) where

-- Trace scenarios of the OpenSpec spec (matched by scripts/hlib-trace.sh):
-- * The recursive operation adds nested objects
-- * A value that is not an integer or an object is refused


import Data.Aeson (Value, object, (.=))
import LangChain.Core.Messages.Usage
  ( UsageError (..)
  , dictIntOp
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "LangChain.Core.Messages.Usage" $ do
  describe "dictIntOp" $ do
    it "merges a and b.c and keeps d and e" $ do
      let left =
            object
              [ "a" .= (1 :: Int)
              , "b"
                  .= object
                    [ "c" .= (2 :: Int)
                    , "d" .= (3 :: Int)
                    ]
              ]
          right =
            object
              [ "a" .= (2 :: Int)
              , "b"
                  .= object
                    [ "c" .= (1 :: Int)
                    , "e" .= (4 :: Int)
                    ]
              ]
          expected =
            object
              [ "a" .= (3 :: Int)
              , "b"
                  .= object
                    [ "c" .= (3 :: Int)
                    , "d" .= (3 :: Int)
                    , "e" .= (4 :: Int)
                    ]
              ]
      dictIntOp (+) 0 0 left right `shouldBe` Right expected

    it "keeps a key that only one side holds with the default" $ do
      let left = object ["a" .= (5 :: Int)]
          right = object ["b" .= (4 :: Int)]
      dictIntOp (+) 0 0 left right
        `shouldBe` Right (object ["a" .= (5 :: Int), "b" .= (4 :: Int)])

    it "subtracts with the floor at zero" $ do
      let left =
            object
              [ "a" .= (5 :: Int)
              , "b" .= (10 :: Int)
              ]
          right =
            object
              [ "a" .= (2 :: Int)
              , "b" .= (3 :: Int)
              , "c" .= (1 :: Int)
              ]
      dictIntOp (\leftInt rightInt -> max (leftInt - rightInt) 0) 0 0 left right
        `shouldBe` Right (object ["a" .= (3 :: Int), "b" .= (7 :: Int), "c" .= (0 :: Int)])

    it "returns UsageTypeError for b as a string" $ do
      let left =
            object
              [ "a" .= (1 :: Int)
              , "b" .= ("string" :: String)
              ]
          right =
            object
              [ "a" .= (2 :: Int)
              , "b" .= (3 :: Int)
              ]
      dictIntOp (+) 0 0 left right
        `shouldBe` Left (UsageTypeError "Only dict and int values are supported")

    it "fails at depth 101 with UsageDepthExceeded" $ do
      let deep = nest 101 (object ["a" .= (1 :: Int)])
      dictIntOp (+) 0 0 deep deep
        `shouldBe` Left (UsageDepthExceeded 100)

-- | Wrap a value in the given number of @{"a": ...}@ objects.
nest :: Int -> Value -> Value
nest 0 value = value
nest depth value = object ["a" .= nest (depth - 1) value]
