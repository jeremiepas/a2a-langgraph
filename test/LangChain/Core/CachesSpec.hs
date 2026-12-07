module LangChain.Core.CachesSpec (spec) where

import Control.Exception (displayException)
import Data.Text (Text)
import LangChain.Core.Caches
  ( Cache (..)
  , CacheError (..)
  , newInMemoryCache
  )
import LangChain.Core.Outputs.ChatResult (GenerationValue (..))
import LangChain.Core.Outputs.Generation (Generation (..))
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldReturn
  , shouldThrow
  )

-- | The tests of the in-memory response cache.
spec :: Spec
spec = describe "LangChain.Core.Caches" $ do
  it "starts empty and returns Nothing on a miss" $ do
    cache <- newInMemoryCache Nothing
    cacheLookup cache "prompt1" "llm_string1" `shouldReturn` Nothing

  it "A bounded cache evicts the oldest entry: evicts prompt1 when prompt3 is written to a cache of two" $ do
    cache <- newInMemoryCache (Just 2)
    cacheUpdate cache "prompt1" "llm_string1" [generation "one"]
    cacheUpdate cache "prompt2" "llm_string2" [generation "two"]
    cacheUpdate cache "prompt3" "llm_string3" [generation "three"]
    cacheLookup cache "prompt1" "llm_string1" `shouldReturn` Nothing
    cacheLookup cache "prompt2" "llm_string2"
      `shouldReturn` Just [generation "two"]
    cacheLookup cache "prompt3" "llm_string3"
      `shouldReturn` Just [generation "three"]

  it "A maximum of zero is refused: fails with maxsize must be greater than 0 for a maximum of zero" $ do
    newInMemoryCache (Just 0)
      `shouldThrow` ( \failure ->
                        displayException (failure :: CacheError)
                          == "maxsize must be greater than 0"
                    )

  it "replaces an existing pair without moving it" $ do
    cache <- newInMemoryCache (Just 2)
    cacheUpdate cache "prompt1" "llm_string1" [generation "one"]
    cacheUpdate cache "prompt2" "llm_string2" [generation "two"]
    cacheUpdate cache "prompt1" "llm_string1" [generation "updated"]
    cacheLookup cache "prompt1" "llm_string1"
      `shouldReturn` Just [generation "updated"]
    cacheUpdate cache "prompt3" "llm_string3" [generation "three"]
    cacheLookup cache "prompt1" "llm_string1" `shouldReturn` Nothing
    cacheLookup cache "prompt2" "llm_string2"
      `shouldReturn` Just [generation "two"]
    cacheLookup cache "prompt3" "llm_string3"
      `shouldReturn` Just [generation "three"]

  it "clears every pair" $ do
    cache <- newInMemoryCache Nothing
    cacheUpdate cache "prompt1" "llm_string1" [generation "one"]
    cacheClear cache
    cacheLookup cache "prompt1" "llm_string1" `shouldReturn` Nothing

-- | Build a plain generation value from its text.
generation :: Text -> GenerationValue
generation text = PlainGeneration (Generation text Nothing)
